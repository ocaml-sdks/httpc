open Navette_kit

(* Responses kept to be revalidated: an immutable map in an [Atomic],
   updated by compare-and-set, as the cookie jar is, so that sessions of
   several domains may share it. *)
module Cache = struct
  type entry = { status : int; headers : (string * string) list; body : string }

  module Keys = Map.Make (String)

  type t = {
    size : int;
    max_body : int;
    entries : (entry * int) Keys.t Atomic.t;  (** and when last used *)
    clock : int Atomic.t;
  }

  let create ?(size = 256) ?(max_body = 1_048_576) () =
    if size < 0 then invalid_arg "Httpc_session.Cache.create: size < 0";
    if max_body < 0 then invalid_arg "Httpc_session.Cache.create: max_body < 0";
    { size; max_body; entries = Atomic.make Keys.empty; clock = Atomic.make 0 }

  let rec update a f =
    let old = Atomic.get a in
    if not (Atomic.compare_and_set a old (f old)) then update a f

  let find t key =
    match Keys.find_opt key (Atomic.get t.entries) with
    | None -> None
    | Some (e, _) ->
        let now = Atomic.fetch_and_add t.clock 1 in
        update t.entries (fun m ->
            match Keys.find_opt key m with
            | Some (e', _) when e' == e -> Keys.add key (e, now) m
            | _ -> m);
        Some e

  (* Out with the least recently used, past [size]. *)
  let add t key e =
    if t.size > 0 && String.length e.body <= t.max_body then
      let now = Atomic.fetch_and_add t.clock 1 in
      update t.entries (fun m ->
          let m = Keys.add key (e, now) m in
          if Keys.cardinal m <= t.size then m
          else
            match
              Keys.fold
                (fun k (_, used) acc ->
                  match acc with
                  | Some (_, used') when used' <= used -> acc
                  | _ -> Some (k, used))
                m None
            with
            | Some (k, _) -> Keys.remove k m
            | None -> m)

  (* The URL and every header that the request starts with, credentials
     included, digested: different users or representations never share
     an entry, and no credential is kept in a key. *)
  let key ~url headers =
    let hs =
      List.sort compare
        (List.map (fun (k, v) -> (String.lowercase_ascii k, v)) headers)
    in
    url ^ " "
    ^ Digest.to_hex
        (Digest.string
           (String.concat "\n" (List.map (fun (k, v) -> k ^ ": " ^ v) hs)))
end

module Make (C : Httpc.Client.S) = struct
  let return = C.Io.return
  let ( let* ) = C.Io.bind

  type auth =
    [ `Basic of string * string
    | `Bearer of string
    | `Headers of (string * string) list ]

  type prepared_body =
    [ `Empty
    | `String of string
    | `Stream of int64 option * (unit -> string option C.io) ]

  type request = {
    meth : Httpc.Client.meth;
    url : string;
    headers : (string * string) list;
    body : prepared_body;
    trusted : bool;
  }

  type t = {
    client : C.t;
    base_url : string option;
    headers : Headers.t;
    auth : auth option;
    cookies : Cookie.Jar.jar option;
    redirects : Redirect.policy;
    retries : int;
    retry_base : float;
    retry_cap : float;
    max_elapsed : float option;
    jitter : (float -> float) option;
    now : unit -> float;
    boundary : unit -> string;
    custom_boundary : bool;
    on_response : (status:int -> headers:(string * string) list -> unit) option;
    on_retry : (attempt:int -> delay:float -> unit) option;
    prepare : (request -> request C.io) option;
    cache : Cache.t option;
  }

  (* A generator for each boundary: domains that share a session cannot
     share one. *)
  let default_boundary () =
    let rng = Random.State.make_self_init () in
    let hex = "0123456789abcdef" in
    let b = Bytes.create 32 in
    Bytes.blit_string "----Navette" 0 b 0 11;
    for i = 11 to 31 do
      Bytes.unsafe_set b i (String.unsafe_get hex (Random.State.int rng 16))
    done;
    Bytes.unsafe_to_string b

  let validate_auth = function
    | Some (`Headers hs) ->
        List.iter
          (fun (k, v) ->
            if not (Headers.is_name k) then
              invalid_arg
                (Printf.sprintf "Httpc_session: invalid auth header name %S" k);
            if not (Headers.is_value v) then
              invalid_arg
                (Printf.sprintf
                   "Httpc_session: invalid auth header value for %S" k))
          hs
    | Some (`Basic _ | `Bearer _) | None -> ()

  let validate_params ~redirects ~retries ~retry_base ~retry_cap ~max_elapsed
      ~auth =
    if redirects.Redirect.max < 0 then
      invalid_arg "Httpc_session: redirects.max must be non-negative";
    if retries < 0 then
      invalid_arg "Httpc_session: retries must be non-negative";
    if (not (Float.is_finite retry_base)) || retry_base < 0. then
      invalid_arg "Httpc_session: retry_base must be finite and non-negative";
    if (not (Float.is_finite retry_cap)) || retry_cap < 0. || retry_cap >= 1e9
    then
      invalid_arg
        "Httpc_session: retry_cap must be finite, non-negative, and < 1e9";
    (match max_elapsed with
    | Some d when (not (Float.is_finite d)) || d < 0. ->
        invalid_arg "Httpc_session: max_elapsed must be finite and non-negative"
    | _ -> ());
    validate_auth auth

  let create ?base_url ?(headers = []) ?auth ?cookies
      ?(redirects = Redirect.default) ?(retries = 2) ?(retry_base = 0.5)
      ?(retry_cap = 30.) ?max_elapsed ?jitter ?(now = Unix.gettimeofday)
      ?boundary ?on_response ?on_retry ?prepare ?cache client =
    validate_params ~redirects ~retries ~retry_base ~retry_cap ~max_elapsed
      ~auth;
    let custom_boundary, boundary =
      match boundary with
      | Some b -> (true, b)
      | None -> (false, default_boundary)
    in
    {
      client;
      base_url;
      headers;
      auth;
      cookies;
      redirects;
      retries;
      retry_base;
      retry_cap;
      max_elapsed;
      jitter;
      now;
      boundary;
      custom_boundary;
      on_response;
      on_retry;
      prepare;
      cache;
    }

  let chain_opt combine a b =
    match (a, b) with
    | None, x | x, None -> x
    | Some f, Some g -> Some (combine f g)

  let with_ ?base_url ?headers ?auth ?redirects ?retries ?retry_base ?retry_cap
      ?max_elapsed ?on_response ?on_retry ?prepare ?cache t =
    let base_url = Option.value base_url ~default:t.base_url in
    let headers =
      match headers with
      | None -> t.headers
      | Some hs -> Headers.with_defaults ~defaults:t.headers hs
    in
    let auth = Option.value auth ~default:t.auth in
    let redirects = Option.value redirects ~default:t.redirects in
    let retries = Option.value retries ~default:t.retries in
    let retry_base = Option.value retry_base ~default:t.retry_base in
    let retry_cap = Option.value retry_cap ~default:t.retry_cap in
    let max_elapsed = Option.value max_elapsed ~default:t.max_elapsed in
    validate_params ~redirects ~retries ~retry_base ~retry_cap ~max_elapsed
      ~auth;
    let on_response =
      chain_opt
        (fun f g ~status ~headers ->
          f ~status ~headers;
          g ~status ~headers)
        t.on_response on_response
    in
    let on_retry =
      chain_opt
        (fun f g ~attempt ~delay ->
          f ~attempt ~delay;
          g ~attempt ~delay)
        t.on_retry on_retry
    in
    let prepare = match prepare with Some _ -> prepare | None -> t.prepare in
    let cache = Option.value cache ~default:t.cache in
    {
      t with
      base_url;
      headers;
      auth;
      redirects;
      retries;
      retry_base;
      retry_cap;
      max_elapsed;
      on_response;
      on_retry;
      prepare;
      cache;
    }

  type body =
    | Empty
    | String of { content_type : string; data : string }
    | Form of (string * string) list
    | Json of string
    | Multipart of Multipart.part list
    | Stream of {
        content_type : string;
        length : int64 option;
        next : unit -> string option C.io;
      }

  type response = {
    status : int;
    headers : (string * string) list;
    body : C.Body.t;
    url : string;
  }

  type error =
    [ `Http of Httpc.Client.error
    | `Too_many_redirects of string
    | `Redirect_refused of string ]

  let error_to_string = function
    | `Http e -> Httpc.Client.error_to_string e
    | `Too_many_redirects url ->
        "too many redirects (last target: " ^ Url.redact url ^ ")"
    | `Redirect_refused m -> "redirect refused: " ^ m

  let encode_multipart t parts =
    let rec try_draw attempts =
      let boundary = t.boundary () in
      try Multipart.encode ~boundary parts
      with Invalid_argument _ as e ->
        if (not t.custom_boundary) && attempts > 0 then try_draw (attempts - 1)
        else raise e
    in
    try_draw 16

  let encode_body t = function
    | Empty -> (`Empty, None)
    | String { content_type; data } -> (`String data, Some content_type)
    | Form params -> (`String (Form.encode params), Some Form.content_type)
    | Json data -> (`String data, Some "application/json")
    | Multipart parts ->
        let ct, data = encode_multipart t parts in
        (`String data, Some ct)
    | Stream { content_type; length; next } ->
        (`Stream (length, next), Some content_type)

  let is_stream = function `Stream _ -> true | `Empty | `String _ -> false

  let to_client_body : prepared_body -> C.body = function
    | `Empty -> C.Empty
    | `String s -> C.String s
    | `Stream (length, next) -> C.Stream { length; next }

  (* Mirrors Httpc.Client.no_content_expected so [prepare] sees the exact
     Content-Length header httpc will put on the wire. *)
  let no_content_expected meth =
    match Method.to_string meth with
    | "GET" | "HEAD" | "DELETE" | "OPTIONS" | "TRACE" -> true
    | _ -> false

  (* Ensure Host and known Content-Length match what httpc sends on the wire
     before [prepare] runs, and strip hop-by-hop Connection headers. *)
  let finalize_headers_for_prepare ~meth ~url ~body headers =
    let headers =
      let h = Headers.remove headers "content-length" in
      let h = Headers.remove h "transfer-encoding" in
      Headers.remove h "connection"
    in
    let headers =
      match Url.parse url with
      | Ok u when not (Headers.mem headers "host") ->
          Headers.set headers "Host" u.authority
      | _ -> headers
    in
    match body with
    | `String s ->
        Headers.set headers "Content-Length" (string_of_int (String.length s))
    | `Stream (Some n, _) ->
        Headers.set headers "Content-Length" (Int64.to_string n)
    | `Empty when not (no_content_expected meth) ->
        Headers.set headers "Content-Length" "0"
    | `Empty | `Stream (None, _) -> headers

  let auth_header_names = function
    | Some (`Headers hs) -> List.map (fun (k, _) -> String.lowercase_ascii k) hs
    | Some (`Basic _ | `Bearer _) -> [ "authorization" ]
    | None -> []

  (* Whatever the redirect policy's [credentials], which may be a list of the
     caller's own. *)
  let strip_auth_if_cross_origin t ~from_url ~to_url headers =
    match auth_header_names t.auth with
    | [] -> headers
    | names ->
        if Url.same_origin from_url to_url then headers
        else
          List.filter
            (fun (k, _) -> not (List.mem (String.lowercase_ascii k) names))
            headers

  let resolve_url t target =
    match Url.parse target with
    | Ok _ -> Ok target
    | Error _ -> (
        match t.base_url with
        | None -> Error target
        | Some base -> (
            match Url.resolve ~base target with
            | Some resolved -> Ok resolved
            | None -> Error target))

  (* Whether the session's credentials go with a request to [url]: only to the
     origin of [base_url], if there is one. An absolute URL may come from a
     response, a [Link] to the next page for instance, and lead elsewhere. *)
  let trusted t url =
    match t.base_url with None -> true | Some base -> Url.same_origin base url

  let setup_call t ~query ~headers ~body ~timeout ~deadline ~target =
    (match timeout with
    | Some d when (not (Float.is_finite d)) || d < 0. ->
        invalid_arg "Httpc_session: timeout must be finite and non-negative"
    | _ -> ());
    (match deadline with
    | Some d when (not (Float.is_finite d)) || d < 0. ->
        invalid_arg "Httpc_session: deadline must be finite and non-negative"
    | _ -> ());
    let start_mono = C.Io.now () in
    let min_opt a b =
      match (a, b) with
      | None, x | x, None -> x
      | Some x, Some y -> Some (Float.min x y)
    in
    let effective_budget = min_opt (min_opt timeout deadline) t.max_elapsed in
    let remaining_budget () =
      match effective_budget with
      | None -> None
      | Some d -> Some (Float.max 0. (d -. (C.Io.now () -. start_mono)))
    in
    let remaining_deadline () =
      match deadline with
      | None -> None
      | Some d -> Some (Float.max 0. (d -. (C.Io.now () -. start_mono)))
    in
    match resolve_url t target with
    | Error _ ->
        Error
          (`Http
             {
               Httpc.Client.sent = false;
               reused = false;
               reason = `Invalid_request "cannot resolve URL";
             })
    | Ok base_resolved ->
        let initial_url =
          match query with
          | [] -> base_resolved
          | qs -> Query.append base_resolved qs
        in
        let initial_body, body_ct = encode_body t body in
        let initial_headers =
          (* Precedence: per-request headers > per-request body Content-Type
             > session auth > session default headers. *)
          let h =
            match body_ct with
            | Some ct ->
                Headers.with_defaults ~defaults:[ ("Content-Type", ct) ] headers
            | None -> headers
          in
          let trusted = trusted t initial_url in
          let h =
            match t.auth with
            | _ when not trusted -> h
            | None -> h
            | Some (`Basic (user, password)) ->
                Headers.with_defaults
                  ~defaults:[ ("Authorization", Auth.basic ~user ~password) ]
                  h
            | Some (`Bearer tok) ->
                Headers.with_defaults
                  ~defaults:[ ("Authorization", Auth.bearer tok) ]
                  h
            | Some (`Headers hs) -> Headers.with_defaults ~defaults:hs h
          in
          let defaults =
            if trusted then t.headers
            else
              List.filter
                (fun (k, _) -> not (Redirect.is_credential t.redirects k))
                t.headers
          in
          Headers.with_defaults ~defaults h
        in
        Ok
          ( initial_url,
            initial_headers,
            initial_body,
            remaining_deadline,
            remaining_budget )

  let notify_response t (resp : C.response) =
    match t.on_response with
    | Some f -> f ~status:resp.status ~headers:resp.headers
    | None -> ()

  let notify_retry t ~attempt ~delay =
    match t.on_retry with Some f -> f ~attempt ~delay | None -> ()

  let classify_response t ~redirects_left ~attempt ~idempotent ~remaining_budget
      ~(prepared : request) ~orig_headers ~orig_body (resp : C.response) =
    (match t.cookies with
    | Some jar ->
        Cookie.Jar.store jar ~now:(t.now ()) ~url:prepared.url resp.headers
    | None -> ());
    notify_response t resp;
    let redir_decision =
      if t.redirects.max = 0 then Ok None
      else
        let redir_req : prepared_body Redirect.request =
          {
            meth = prepared.meth;
            url = prepared.url;
            headers = orig_headers;
            body = (match orig_body with `Empty -> None | b -> Some b);
          }
        in
        Redirect.next t.redirects redir_req ~status:resp.status
          ~headers:resp.headers
    in
    match redir_decision with
    | Error `Downgrade ->
        `Stop (Error (`Redirect_refused "https-to-http downgrade refused"))
    | Error (`Bad_location loc) ->
        `Stop
          (Error (`Redirect_refused ("bad Location header: " ^ Url.redact loc)))
    | Error `Cross_origin_body ->
        `Stop
          (Error
             (`Redirect_refused
                "a redirect to another origin would carry the request's body"))
    | Ok (Some next_req) ->
        if redirects_left <= 0 then
          `Stop (Error (`Too_many_redirects next_req.url))
        else
          let next_body = Option.value next_req.body ~default:`Empty in
          if is_stream next_body then
            `Stop
              (Error
                 (`Redirect_refused "cannot redirect a streamed request body"))
          else
            let next_headers =
              strip_auth_if_cross_origin t ~from_url:prepared.url
                ~to_url:next_req.url next_req.headers
            in
            `Redirect ({ next_req with headers = next_headers }, next_body)
    | Ok None ->
        let is_retryable_status =
          (resp.status = 429 || resp.status = 503)
          && attempt < t.retries && idempotent
          && not (is_stream orig_body)
        in
        if is_retryable_status then
          let ra = Retry.retry_after_headers ~now:(t.now ()) resp.headers in
          let wait =
            Retry.delay ?jitter:t.jitter ?retry_after:ra ~initial:t.retry_base
              ~max_delay:t.retry_cap (attempt + 1)
          in
          let within_budget =
            Float.is_finite wait && wait <= t.retry_cap
            &&
            match remaining_budget () with
            | None -> true
            | Some rem -> wait < rem
          in
          if within_budget then `Retry wait else `Deliver
        else `Deliver

  let can_retry_error t ~attempt ~orig_body ~remaining_budget
      (e : Httpc.Client.error) =
    let retryable =
      (Httpc.Client.is_retryable_unsent e || e.reason = `Refused)
      && attempt < t.retries
      && not (is_stream orig_body)
    in
    if not retryable then None
    else
      let wait =
        Retry.backoff ?jitter:t.jitter ~initial:t.retry_base
          ~max_delay:t.retry_cap (attempt + 1)
      in
      let within_budget =
        Float.is_finite wait && wait <= t.retry_cap
        &&
        match remaining_budget () with
        | None -> true
        | Some rem -> wait < rem
      in
      if within_budget then Some wait else None

  (* How a request came to its URL: the call's own, or a redirect's. Once a
     redirect has left the origin, one that comes back is not trusted: the
     other origin chose the URL. *)
  type via = Call | Redirected | Crossed

  let via_redirect via ~initial_url ~url =
    if via = Crossed || not (Url.same_origin initial_url url) then Crossed
    else Redirected

  let jar_cookie t ~url =
    Option.bind t.cookies (fun jar ->
        Cookie.Jar.header jar ~now:(t.now ()) ~url)

  let before_prepare t ~initial_url ~via ~meth ~url ~headers ~cookie ~body =
    let hdrs_with_cookies =
      match cookie with
      | Some c when not (Headers.mem headers "cookie") ->
          Headers.add headers "Cookie" c
      | _ -> headers
    in
    {
      meth;
      url;
      headers = finalize_headers_for_prepare ~meth ~url ~body hdrs_with_cookies;
      body;
      (* Where the session sends its own credentials: the origin of
         [base_url], and not past a redirect to another origin. *)
      trusted =
        trusted t initial_url && via <> Crossed
        && Url.same_origin initial_url url;
    }

  (* [sent]: whether an earlier attempt was. The server may have processed that
     one, whatever became of the last. *)
  let http_error ~sent (e : Httpc.Client.error) =
    Error (`Http { e with sent = sent || e.sent })

  let timeout_error ~sent =
    Error (`Http { Httpc.Client.sent; reused = false; reason = `Timeout })

  (* What a stored response needs: the jar's cookies that its key holds, and
     its validators. They go with the request only as long as it is the one
     that the key describes: to the call's own URL, and with these cookies,
     which a redirect or a response that is retried may change. *)
  type conditional = {
    for_cookie : string option;
    validators : (string * string) list;
  }

  let prepare_attempt t ~initial_url ~via ~meth ~url ~headers ~body ~conditional
      ~remaining_budget =
    let cookie = jar_cookie t ~url in
    let described, validators =
      match conditional with
      | Some c when via = Call && c.for_cookie = cookie -> (true, c.validators)
      | _ -> (false, [])
    in
    let request headers =
      before_prepare t ~initial_url ~via ~meth ~url ~headers ~cookie ~body
    in
    let pre =
      request (if validators = [] then headers else headers @ validators)
    in
    let prepare hook =
      let* (r : request) = hook pre in
      let unchanged name =
        Headers.get_all r.headers name = Headers.get_all pre.headers name
      in
      if not described then return (r, false)
      else if r.url <> pre.url || r.meth <> pre.meth || not (unchanged "host")
      then
        (* A validator belongs to just one resource. If the hook changed
           it, start again without the validator, so a signature still
           covers exactly the headers we send. *)
        if validators = [] then return (r, false)
        else
          let* r = hook (request headers) in
          return (r, false)
      else return (r, unchanged "if-none-match" && unchanged "if-modified-since")
    in
    match (remaining_budget (), t.prepare) with
    | _, None -> return (`Ok (pre, described))
    (* Io.with_timeout accepts finite durations below 1e9 seconds. *)
    | Some d, Some hook when d < 1e9 ->
        C.Io.with_timeout t.client d (fun () -> prepare hook)
    | _, Some hook ->
        let* v = prepare hook in
        return (`Ok v)

  (* [f] is told whether the response is to the request that [conditional]
     describes. *)
  let request_conditional t ?idempotent ?decompress ?conditional meth setup f =
    match setup with
    | Error _ as e -> return e
    | Ok
        ( initial_url,
          initial_headers,
          initial_body,
          remaining_deadline,
          remaining_budget ) ->
        let rec step ~sent ~via ~redirects_left ~attempt ~meth ~url ~headers
            ~body =
          match remaining_budget () with
          | Some d when d <= 0. -> return (timeout_error ~sent)
          | _ -> (
              let* result =
                prepare_attempt t ~initial_url ~via ~meth ~url ~headers ~body
                  ~conditional ~remaining_budget
              in
              match (result, remaining_budget ()) with
              | `Timeout, _ -> return (timeout_error ~sent)
              | _, Some d when d <= 0. -> return (timeout_error ~sent)
              | `Ok (prepared, described), head_deadline -> (
                  let eff_idem =
                    match idempotent with
                    | Some b -> b
                    | None -> Method.is_idempotent prepared.meth
                  in
                  let attempt_deadline = remaining_deadline () in
                  let c_req : C.request =
                    {
                      meth = prepared.meth;
                      url = prepared.url;
                      headers = prepared.headers;
                      body = to_client_body prepared.body;
                    }
                  in
                  let* outcome =
                    C.with_response t.client ?head_deadline
                      ?deadline:attempt_deadline ~idempotent:eff_idem
                      ?decompress c_req (fun (resp : C.response) ->
                        match
                          classify_response t ~redirects_left ~attempt
                            ~idempotent:eff_idem ~remaining_budget ~prepared
                            ~orig_headers:headers ~orig_body:body resp
                        with
                        | `Stop err -> return (`Done err)
                        | `Redirect (next_req, next_body) ->
                            return (`Redirect (next_req, next_body))
                        | `Retry wait -> return (`Retry wait)
                        | `Deliver ->
                            let* v =
                              f ~described
                                {
                                  status = resp.status;
                                  headers = resp.headers;
                                  body = resp.body;
                                  url = prepared.url;
                                }
                            in
                            return (`Done (Ok v)))
                  in
                  match outcome with
                  | Ok (`Done res) -> return res
                  | Ok (`Redirect (next_req, next_body)) ->
                      step ~sent:true
                        ~via:(via_redirect via ~initial_url ~url:next_req.url)
                        ~redirects_left:(redirects_left - 1) ~attempt:0
                        ~meth:next_req.meth ~url:next_req.url
                        ~headers:next_req.headers ~body:next_body
                  | Ok (`Retry wait) ->
                      notify_retry t ~attempt:(attempt + 1) ~delay:wait;
                      let* () = C.Io.sleep t.client wait in
                      step ~sent:true ~via ~redirects_left
                        ~attempt:(attempt + 1) ~meth ~url ~headers ~body
                  | Error e -> (
                      match
                        can_retry_error t ~attempt ~orig_body:body
                          ~remaining_budget e
                      with
                      | None -> return (http_error ~sent e)
                      | Some wait ->
                          notify_retry t ~attempt:(attempt + 1) ~delay:wait;
                          let* () = C.Io.sleep t.client wait in
                          step ~sent:(sent || e.sent) ~via ~redirects_left
                            ~attempt:(attempt + 1) ~meth ~url ~headers ~body)))
        in
        step ~sent:false ~via:Call ~redirects_left:t.redirects.max ~attempt:0
          ~meth ~url:initial_url ~headers:initial_headers ~body:initial_body

  let request t ?(query = []) ?(headers = []) ?(body = Empty) ?timeout ?deadline
      ?idempotent ?decompress meth target f =
    let setup = setup_call t ~query ~headers ~body ~timeout ~deadline ~target in
    request_conditional t ?idempotent ?decompress meth setup
      (fun ~described:_ resp -> f resp)

  let send t ?(query = []) ?(headers = []) ?(body = Empty) ?timeout ?deadline
      ?idempotent ?decompress meth target =
    match setup_call t ~query ~headers ~body ~timeout ~deadline ~target with
    | Error _ as e -> return e
    | Ok
        ( initial_url,
          initial_headers,
          initial_body,
          remaining_deadline,
          remaining_budget ) ->
        let rec step ~sent ~via ~redirects_left ~attempt ~meth ~url ~headers
            ~body =
          match remaining_budget () with
          | Some d when d <= 0. -> return (timeout_error ~sent)
          | _ -> (
              let* result =
                prepare_attempt t ~initial_url ~via ~meth ~url ~headers ~body
                  ~conditional:None ~remaining_budget
              in
              match (result, remaining_budget ()) with
              | `Timeout, _ -> return (timeout_error ~sent)
              | _, Some d when d <= 0. -> return (timeout_error ~sent)
              | `Ok (prepared, _), head_deadline -> (
                  let eff_idem =
                    match idempotent with
                    | Some b -> b
                    | None -> Method.is_idempotent prepared.meth
                  in
                  let attempt_deadline = remaining_deadline () in
                  let c_req : C.request =
                    {
                      meth = prepared.meth;
                      url = prepared.url;
                      headers = prepared.headers;
                      body = to_client_body prepared.body;
                    }
                  in
                  let* res =
                    C.send t.client ?head_deadline ?deadline:attempt_deadline
                      ~idempotent:eff_idem ?decompress c_req
                  in
                  match res with
                  | Ok (resp : C.response) -> (
                      let decision =
                        try
                          classify_response t ~redirects_left ~attempt
                            ~idempotent:eff_idem ~remaining_budget ~prepared
                            ~orig_headers:headers ~orig_body:body resp
                        with exn ->
                          C.Body.abort resp.body;
                          raise exn
                      in
                      match decision with
                      | `Stop err ->
                          C.Body.abort resp.body;
                          return err
                      | `Redirect (next_req, next_body) ->
                          C.Body.abort resp.body;
                          step ~sent:true
                            ~via:
                              (via_redirect via ~initial_url ~url:next_req.url)
                            ~redirects_left:(redirects_left - 1) ~attempt:0
                            ~meth:next_req.meth ~url:next_req.url
                            ~headers:next_req.headers ~body:next_body
                      | `Retry wait ->
                          C.Body.abort resp.body;
                          notify_retry t ~attempt:(attempt + 1) ~delay:wait;
                          let* () = C.Io.sleep t.client wait in
                          step ~sent:true ~via ~redirects_left
                            ~attempt:(attempt + 1) ~meth ~url ~headers ~body
                      | `Deliver ->
                          return
                            (Ok
                               {
                                 status = resp.status;
                                 headers = resp.headers;
                                 body = resp.body;
                                 url = prepared.url;
                               }))
                  | Error e -> (
                      match
                        can_retry_error t ~attempt ~orig_body:body
                          ~remaining_budget e
                      with
                      | None -> return (http_error ~sent e)
                      | Some wait ->
                          notify_retry t ~attempt:(attempt + 1) ~delay:wait;
                          let* () = C.Io.sleep t.client wait in
                          step ~sent:(sent || e.sent) ~via ~redirects_left
                            ~attempt:(attempt + 1) ~meth ~url ~headers ~body)))
        in
        step ~sent:false ~via:Call ~redirects_left:t.redirects.max ~attempt:0
          ~meth ~url:initial_url ~headers:initial_headers ~body:initial_body

  let string_result res =
    match res with
    | Error _ as e -> return e
    | Ok (status, Ok s) -> return (Ok (status, s))
    | Ok (_, Error e) -> return (Error (`Http e))

  (* Reuse the same setup so the cache lookup and any preparation count
     towards the call's original time budget. *)
  let get_string t ?(query = []) ?(headers = []) ?max ?timeout url =
    let setup =
      setup_call t ~query ~headers ~body:Empty ~timeout ~deadline:None
        ~target:url
    in
    match setup with
    | Error _ as e -> return e
    | Ok (url', headers', _, _, _) -> (
        match if Conditional.revalidates headers' then None else t.cache with
        | None ->
            let* res =
              request_conditional t `GET setup (fun ~described:_ resp ->
                  let* body = C.Body.to_string ?max resp.body in
                  return (resp.status, body))
            in
            string_result res
        | Some cache ->
            (* The jar's cookies tell users apart as credentials do. *)
            let for_cookie = jar_cookie t ~url:url' in
            let cookie =
              match for_cookie with Some c -> [ ("cookie", c) ] | None -> []
            in
            let key = Cache.key ~url:url' (headers' @ cookie) in
            (* A [prepare] hook may add credentials that the key cannot
               hold, as a signer's change at each attempt: then only an
               [ETag], which names a representation, says that a 304 is
               about the same one, where [If-Modified-Since] would take
               another user's version as unchanged. Another session, without
               a hook, may have stored the entry. *)
            let names_version headers =
              Option.is_none t.prepare
              || Option.is_some (Headers.get headers "etag")
            in
            (* A response worth keeping: not one that varies on anything
               ([Vary: *]). *)
            let keep (resp : response) =
              Conditional.storable ~status:resp.status resp.headers
              && (not
                    (List.exists
                       (fun v ->
                         List.exists
                           (fun s -> String.trim s = "*")
                           (String.split_on_char ',' v))
                       (Headers.get_all resp.headers "vary")))
              && names_version resp.headers
            in
            let usable (e : Cache.entry) =
              String.length e.body <= Option.value max ~default:max_int
              && names_version e.headers
            in
            let entry =
              match Cache.find cache key with
              | Some e when usable e -> Some e
              | _ -> None
            in
            let validators =
              match entry with
              | Some e -> Conditional.validators e.headers
              | None -> []
            in
            let* res =
              request_conditional t ~conditional:{ for_cookie; validators } `GET
                setup (fun ~described resp ->
                  match entry with
                  | Some e when resp.status = 304 && described ->
                      let e =
                        {
                          e with
                          headers =
                            Conditional.refresh ~stored:e.headers resp.headers;
                        }
                      in
                      Cache.add cache key e;
                      return (e.status, Ok e.body)
                  | _ ->
                      let* body = C.Body.to_string ?max resp.body in
                      (match body with
                      | Ok body when described && keep resp ->
                          Cache.add cache key
                            {
                              status = resp.status;
                              headers = resp.headers;
                              body;
                            }
                      | _ -> ());
                      return (resp.status, body))
            in
            string_result res)

  let post_json t ?query ?headers ?max ?timeout url json =
    let* res =
      request t ?query ?headers ~body:(Json json) ?timeout `POST url
        (fun resp ->
          let* body = C.Body.to_string ?max resp.body in
          return (resp.status, body))
    in
    string_result res

  let header resp name = Headers.get resp.headers name

  let content_type resp =
    match Headers.get resp.headers "content-type" with
    | Some v -> Media_type.parse v
    | None -> None

  let links resp =
    List.concat_map Link.parse (Headers.get_all resp.headers "link")
end
