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

type retry = {
  max_retries : int;
  initial_delay : float;
  max_delay : float;
  jitter : (float -> float) option;
}

let default_retry =
  { max_retries = 2; initial_delay = 0.5; max_delay = 30.; jitter = None }

module Make (C : Httpc.Client.S) = struct
  let return = C.Io.return
  let ( let* ) = C.Io.bind

  type auth =
    [ `Basic of string * string
    | `Bearer of string
    | `Bearer_provider of unit -> string C.io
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
    cookies : Cookie.Jar.t option;
    redirects : Redirect.policy;
    retry : retry;
    headers_timeout : float option;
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
    | Some (`Basic (user, password)) ->
        ignore (Auth.basic ~user ~password : string)
    | Some (`Bearer token) -> ignore (Auth.bearer token : string)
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
    | Some (`Bearer_provider _) | None -> ()

  let validate_params ~redirects ~retry ~headers_timeout ~auth =
    if redirects.Redirect.max < 0 then
      invalid_arg "Httpc_session: redirects.max must be non-negative";
    if retry.max_retries < 0 then
      invalid_arg "Httpc_session: retry.max_retries must be non-negative";
    if (not (Float.is_finite retry.initial_delay)) || retry.initial_delay < 0.
    then
      invalid_arg
        "Httpc_session: retry.initial_delay must be finite and non-negative";
    if
      (not (Float.is_finite retry.max_delay))
      || retry.max_delay < 0. || retry.max_delay >= 1e9
    then
      invalid_arg
        "Httpc_session: retry.max_delay must be finite, non-negative, and < 1e9";
    (match headers_timeout with
    | Some d when (not (Float.is_finite d)) || d < 0. ->
        invalid_arg
          "Httpc_session: headers_timeout must be finite and non-negative"
    | _ -> ());
    validate_auth auth

  let create ?base_url ?(headers = []) ?auth ?cookies
      ?(redirects = Redirect.default) ?(retry = default_retry) ?headers_timeout
      ?(now = Unix.gettimeofday) ?boundary ?on_response ?on_retry ?prepare
      ?cache client =
    validate_params ~redirects ~retry ~headers_timeout ~auth;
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
      retry;
      headers_timeout;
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

  let with_ ?base_url ?headers ?auth ?redirects ?retry ?headers_timeout
      ?on_response ?on_retry ?prepare ?cache t =
    let base_url = Option.value base_url ~default:t.base_url in
    let headers =
      match headers with
      | None -> t.headers
      | Some hs -> Headers.with_defaults ~defaults:t.headers hs
    in
    let auth = Option.value auth ~default:t.auth in
    let redirects = Option.value redirects ~default:t.redirects in
    let retry = Option.value retry ~default:t.retry in
    let headers_timeout =
      Option.value headers_timeout ~default:t.headers_timeout
    in
    validate_params ~redirects ~retry ~headers_timeout ~auth;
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
      retry;
      headers_timeout;
      on_response;
      on_retry;
      prepare;
      cache;
    }

  type part_data =
    | Data of string
    | Data_stream of {
        length : int64 option;
        next : unit -> string option C.io;
        release : unit -> unit;
      }

  type stream_part = {
    name : string;
    filename : string option;
    content_type : string option;
    data : part_data;
  }

  type body =
    | Empty
    | String of { content_type : string; data : string }
    | Form of (string * string) list
    | Json of string
    | Multipart of Multipart.part list
    | Multipart_stream of stream_part list
    | Stream of {
        content_type : string;
        length : int64 option;
        next : unit -> string option C.io;
        release : unit -> unit;
      }

  let stream ~content_type ?length ?(release = ignore) next =
    Stream { content_type; length; next; release }

  type 'body response_of = {
    status : int;
    headers : (string * string) list;
    body : 'body;
    url : string;
  }

  type response = C.Body.t response_of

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
    List.iter
      (fun (p : Multipart.part) ->
        match p.content_type with
        | Some ct when not (Headers.is_value ct) ->
            invalid_arg "Navette_kit.Multipart.encode: invalid content-type"
        | _ -> ())
      parts;
    let rec try_draw attempts =
      let boundary = t.boundary () in
      try Multipart.encode ~boundary parts
      with Invalid_argument _ as e ->
        if (not t.custom_boundary) && attempts > 0 then try_draw (attempts - 1)
        else raise e
    in
    try_draw 16

  (* [release], to call once. What it raises goes to the client's
     [on_error]. *)
  let once t release =
    let called = ref false in
    fun () ->
      if not !called then (
        called := true;
        try release () with e -> C.Io.report t.client e)

  (* The parts, one after the other. Each is released after its last piece,
     and those left when the client is done with the whole. *)
  let multipart_stream t parts =
    let parts =
      List.map
        (fun part ->
          match part.data with
          | Data _ -> (part, ignore)
          | Data_stream { release; _ } -> (part, once t release))
        parts
    in
    let release () = List.iter (fun (_, release) -> release ()) parts in
    let build () =
      let boundary = t.boundary () in
      let content_type = Multipart.content_type ~boundary in
      let segments =
        List.concat_map
          (fun ((part : stream_part), release) ->
            let header =
              Multipart.part_header ~boundary ?filename:part.filename
                ?content_type:part.content_type part.name
            in
            [
              `Text header;
              (match part.data with
              | Data s -> `Text s
              | Data_stream { length; next; _ } ->
                  Option.iter
                    (fun n ->
                      if n < 0L then
                        invalid_arg "Httpc_session: a negative part length")
                    length;
                  `Data (part.name, length, next, release));
              `Text Multipart.part_end;
            ])
          parts
        @ [ `Text (Multipart.closing ~boundary) ]
      in
      let length =
        List.fold_left
          (fun total segment ->
            match (total, segment) with
            | Some total, `Text s ->
                Some (Int64.add total (Int64.of_int (String.length s)))
            | Some total, `Data (_, Some n, _, _) -> Some (Int64.add total n)
            | None, _ | _, `Data (_, None, _, _) -> None)
          (Some 0L) segments
      in
      let left = ref segments and written = ref 0L in
      let wrong_length name what =
        C.Io.fail
          (Failure
             (Printf.sprintf "the part %S is %s than its length" name what))
      in
      let rec next () =
        match !left with
        | [] -> return None
        | `Text s :: rest ->
            left := rest;
            return (Some s)
        | `Data (name, length, next_piece, release) :: rest -> (
            let* piece = next_piece () in
            match (piece, length) with
            | Some s, _ -> (
                written := Int64.add !written (Int64.of_int (String.length s));
                match length with
                | Some n when !written > n -> wrong_length name "longer"
                | _ -> return piece)
            | None, Some n when !written < n -> wrong_length name "shorter"
            | None, _ ->
                release ();
                written := 0L;
                left := rest;
                next ())
      in
      Stream { content_type; length; next; release }
    in
    try build ()
    with e ->
      release ();
      raise e

  let encode_body t = function
    | Empty -> (`Empty, None)
    | String { content_type; data } -> (`String data, Some content_type)
    | Form params -> (`String (Form.encode params), Some Form.content_type)
    | Json data -> (`String data, Some "application/json")
    | Multipart parts ->
        let ct, data = encode_multipart t parts in
        (`String data, Some ct)
    | Multipart_stream _ -> assert false (* a [Stream]: see [releasing] *)
    | Stream { content_type; length; next; release = _ } ->
        (`Stream (length, next), Some content_type)

  let is_stream = function `Stream _ -> true | `Empty | `String _ -> false

  (* [release] is that of the call's own body, if it is a stream. The client
     calls it, unless [prepare] put another body in its place. *)
  let to_client_body ~release : prepared_body -> C.body = function
    | `Empty ->
        release ();
        C.Empty
    | `String s ->
        release ();
        C.String s
    | `Stream (length, next) -> C.Stream { length; next; release }

  (* Runs a call, and calls its body's [release] once if the client does not:
     when the call fails before the client has the request, for instance. With
     a response, the client calls it when the response ends. *)
  let releasing t body f =
    let body =
      match body with
      | Multipart_stream parts -> multipart_stream t parts
      | body -> body
    in
    match body with
    | Empty | String _ | Form _ | Json _ | Multipart _ | Multipart_stream _ ->
        f ~release:ignore body
    | Stream { release; _ } ->
        let release = once t release in
        let responded = ref false in
        C.Io.protect
          (fun () ->
            let* r = f ~release body in
            responded := Result.is_ok r;
            return r)
          ~finally:(fun () -> if not !responded then release ())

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
    | Some (`Basic _ | `Bearer _ | `Bearer_provider _) -> [ "authorization" ]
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

  let setup_call t ~query ~headers ~body ~headers_timeout ~total_timeout ~target
      =
    let check name = function
      (* The negation: [nan] fails too. *)
      | Some d when not (d >= 0. && d < 1e9) ->
          invalid_arg
            ("Httpc_session: " ^ name
           ^ " must be a duration in seconds, non-negative and < 1e9")
      | _ -> ()
    in
    check "headers_timeout" headers_timeout;
    check "total_timeout" total_timeout;
    let start_mono = C.Io.now () in
    let min_opt a b =
      match (a, b) with
      | None, x | x, None -> x
      | Some x, Some y -> Some (Float.min x y)
    in
    let effective_budget =
      min_opt (min_opt headers_timeout total_timeout) t.headers_timeout
    in
    let limit =
      match (total_timeout, min_opt headers_timeout t.headers_timeout) with
      | Some _, None -> `Total_timeout
      | Some total, Some headers when total < headers -> `Total_timeout
      | _ -> `Headers_timeout
    in
    let remaining_at now = function
      | None -> None
      | Some d -> Some (Float.max 0. (d -. (now -. start_mono)))
    in
    let remaining_budget () = remaining_at (C.Io.now ()) effective_budget in
    let remaining_pair () =
      let now = C.Io.now () in
      (remaining_at now effective_budget, remaining_at now total_timeout)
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
            | Some (`Bearer_provider _) -> h (* at each attempt *)
          in
          let defaults =
            if trusted then
              match t.auth with
              | Some (`Bearer_provider _) ->
                  (* As the other credentials, the token replaces them. *)
                  Headers.remove t.headers "authorization"
              | _ -> t.headers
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
            remaining_pair,
            remaining_budget,
            limit )

  let store_cookies t ~url headers =
    match t.cookies with
    | Some jar -> Cookie.Jar.store jar ~now:(t.now ()) ~url headers
    | None -> ()

  let notify_response t ~status ~headers =
    match t.on_response with Some f -> f ~status ~headers | None -> ()

  let notify_retry t ~attempt ~delay =
    match t.on_retry with Some f -> f ~attempt ~delay | None -> ()

  let classify_response t ~redirects_left ~attempt ~idempotent ~remaining_budget
      ~(prepared : request) ~orig_headers ~orig_body (resp : C.response) =
    store_cookies t ~url:prepared.url resp.headers;
    notify_response t ~status:resp.status ~headers:resp.headers;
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
          && attempt < t.retry.max_retries
          && idempotent
          && not (is_stream orig_body)
        in
        if is_retryable_status then
          let ra = Retry.retry_after_headers ~now:(t.now ()) resp.headers in
          let wait =
            Retry.delay ?jitter:t.retry.jitter ?retry_after:ra
              ~initial:t.retry.initial_delay ~max_delay:t.retry.max_delay
              (attempt + 1)
          in
          let within_budget =
            Float.is_finite wait && wait <= t.retry.max_delay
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
      && attempt < t.retry.max_retries
      && not (is_stream orig_body)
    in
    if not retryable then None
    else
      let wait =
        Retry.backoff ?jitter:t.retry.jitter ~initial:t.retry.initial_delay
          ~max_delay:t.retry.max_delay (attempt + 1)
      in
      let within_budget =
        Float.is_finite wait && wait <= t.retry.max_delay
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

  (* Where the session sends its own credentials: the origin of [base_url], and
     not past a redirect to another origin. *)
  let credentials_go t ~initial_url ~via ~url =
    trusted t initial_url && via <> Crossed && Url.same_origin initial_url url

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
      trusted = credentials_go t ~initial_url ~via ~url;
    }

  (* [sent]: whether an earlier attempt was. The server may have processed that
     one, whatever became of the last. *)
  let http_error ~sent (e : Httpc.Client.error) =
    Error (`Http { e with sent = sent || e.sent })

  let timeout_error ~limit ~sent =
    Error
      (`Http
         {
           Httpc.Client.sent;
           reused = false;
           reason = `Timeout { phase = `Prepare; limit };
         })

  (* The client has the call's limit as its [headers_timeout], even when the
     program gave a [total_timeout]: [limit] is what it gave. *)
  let name_limit ~limit (e : Httpc.Client.error) =
    match e.reason with
    | `Timeout ({ limit = `Headers_timeout; _ } as timeout) ->
        { e with reason = `Timeout { timeout with limit } }
    | _ -> e

  (* What a stored response needs: the jar's cookies that its key holds, an
     initial bearer token resolved upfront for [Cache.key] (if any), and its
     validators. They go with the request only as long as it is the one that
     the key describes: to the call's own URL, and with these cookies, which a
     redirect or a response that is retried may change. *)
  type conditional = {
    for_cookie : string option;
    for_auth : string option;
    validators : (string * string) list;
  }

  let prepare_attempt t ~initial_url ~via ~attempt ~meth ~url ~headers ~body
      ~conditional ~remaining_budget =
    let cookie = jar_cookie t ~url in
    let run ~headers ~auth_ok hook =
      let described, validators =
        match conditional with
        | Some c when via = Call && c.for_cookie = cookie && auth_ok c.for_auth
          ->
            (true, c.validators)
        | _ -> (false, [])
      in
      let request headers =
        before_prepare t ~initial_url ~via ~meth ~url ~headers ~cookie ~body
      in
      let pre =
        request (if validators = [] then headers else headers @ validators)
      in
      match hook with
      | None -> return (pre, pre, described)
      | Some hook ->
          let* (r : request) = hook pre in
          let unchanged name =
            Headers.get_all r.headers name = Headers.get_all pre.headers name
          in
          if not described then return (pre, r, false)
          else if
            r.url <> pre.url || r.meth <> pre.meth || not (unchanged "host")
          then
            (* A validator belongs to just one resource. If the hook changed
               it, start again without the validator, so a signature still
               covers exactly the headers we send. *)
            if validators = [] then return (pre, r, false)
            else
              let* r = hook (request headers) in
              return (pre, r, false)
          else
            return
              ( pre,
                r,
                unchanged "if-none-match" && unchanged "if-modified-since" )
    in
    (* The token, where the session sends its credentials, unless the call has
       an [Authorization] of its own. *)
    let pre_auth =
      match conditional with
      | Some { for_auth = Some a; _ } when via = Call && attempt = 0 -> Some a
      | _ -> None
    in
    let provider =
      match (pre_auth, t.auth) with
      | Some _, _ -> None
      | None, Some (`Bearer_provider token)
        when credentials_go t ~initial_url ~via ~url
             && not (Headers.mem headers "authorization") ->
          Some token
      | _ -> None
    in
    let prepare () =
      match (pre_auth, provider) with
      | Some a, _ ->
          run
            ~headers:(Headers.set headers "Authorization" a)
            ~auth_ok:(fun _ -> true)
            t.prepare
      | None, None -> run ~headers ~auth_ok:Option.is_none t.prepare
      | None, Some token ->
          let* token = token () in
          let auth = Auth.bearer token in
          run
            ~headers:(Headers.set headers "Authorization" auth)
            ~auth_ok:(fun expected -> expected = Some auth)
            t.prepare
    in
    match remaining_budget () with
    (* Io.with_timeout accepts finite durations below 1e9 seconds. *)
    | Some d
      when d < 1e9 && (Option.is_some provider || Option.is_some t.prepare) ->
        C.Io.with_timeout t.client d prepare
    | _ ->
        let* v = prepare () in
        return (`Ok v)

  (* What an attempt leads to. *)
  type 'a outcome =
    [ `Done of ('a, error) result
    | `Redirect of prepared_body Redirect.request * prepared_body
    | `Retry of float ]

  (* How an attempt is sent, and who frees its response. *)
  type 'a exchange =
    headers_timeout:float option ->
    total_timeout:float option ->
    idempotent:bool ->
    headers:(string * string) list ->
    body:C.body ->
    Method.t ->
    string ->
    (C.response -> 'a outcome C.io) ->
    ('a outcome, Httpc.Client.error) result C.io

  (* The response is freed once it is handled. *)
  let scoped t ?start_timeout ?attempt_timeout ?response_timeout ?read_timeout
      ?decompress () : _ exchange =
   fun ~headers_timeout ~total_timeout ~idempotent ~headers ~body meth url
       handle ->
    C.with_response t.client ?start_timeout ?attempt_timeout ?headers_timeout
      ?response_timeout ?read_timeout ?total_timeout ~idempotent ?decompress
      ~headers ~body meth url (fun resp ->
        let* outcome = handle resp in
        return (Ok outcome))

  (* The final response goes to the caller, who frees it. The others are
     aborted. *)
  let handed_over t ?start_timeout ?attempt_timeout ?response_timeout
      ?read_timeout ?decompress () : _ exchange =
   fun ~headers_timeout ~total_timeout ~idempotent ~headers ~body meth url
       handle ->
    let* r =
      C.send t.client ?start_timeout ?attempt_timeout ?headers_timeout
        ?response_timeout ?read_timeout ?total_timeout ~idempotent ?decompress
        ~headers ~body meth url
    in
    match r with
    | Error e -> return (Error e)
    | Ok resp ->
        let kept = ref false in
        C.Io.protect
          (fun () ->
            let* outcome = handle resp in
            (match outcome with `Done (Ok _) -> kept := true | _ -> ());
            return (Ok outcome))
          ~finally:(fun () -> if not !kept then C.Body.abort resp.body)

  (* The attempts of a call: its redirects and its retries. [f] gets the final
     response, and is told whether it answers the request that [conditional]
     describes. *)
  let run t ?idempotent ?conditional ~release ~(exchange : _ exchange) meth
      setup f =
    match setup with
    | Error _ as e -> return e
    | Ok
        ( initial_url,
          initial_headers,
          initial_body,
          remaining_pair,
          remaining_budget,
          limit ) ->
        let rec step ~sent ~via ~redirects_left ~attempt ~meth ~url ~headers
            ~body =
          match remaining_budget () with
          | Some d when d <= 0. -> return (timeout_error ~limit ~sent)
          | _ -> (
              let* result =
                prepare_attempt t ~initial_url ~via ~attempt ~meth ~url ~headers
                  ~body ~conditional ~remaining_budget
              in
              let headers_timeout, total_timeout = remaining_pair () in
              match (result, headers_timeout) with
              | `Timeout, _ -> return (timeout_error ~limit ~sent)
              | _, Some d when d <= 0. -> return (timeout_error ~limit ~sent)
              | `Ok (pre, prepared, described), headers_timeout -> (
                  let eff_idem =
                    match idempotent with
                    | Some b -> b
                    | None -> Method.is_idempotent prepared.meth
                  in
                  let* outcome =
                    exchange ~headers_timeout ~total_timeout
                      ~idempotent:eff_idem ~headers:prepared.headers
                      ~body:(to_client_body ~release prepared.body)
                      prepared.meth prepared.url (fun (resp : C.response) ->
                        match
                          classify_response t ~redirects_left ~attempt
                            ~idempotent:eff_idem ~remaining_budget ~prepared
                            ~orig_headers:headers ~orig_body:body resp
                        with
                        | `Stop err -> return (`Done err)
                        | (`Redirect _ | `Retry _) as again -> return again
                        | `Deliver ->
                            let* v =
                              f ~described ~pre ~prepared
                                {
                                  status = resp.status;
                                  headers = resp.headers;
                                  body = resp.body;
                                  url = prepared.url;
                                }
                            in
                            (* Not an [Error] of the exchange, which could be
                               retried: [f] has had the response. *)
                            return
                              (`Done (Result.map_error (fun e -> `Http e) v)))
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
                      | None -> return (http_error ~sent (name_limit ~limit e))
                      | Some wait ->
                          notify_retry t ~attempt:(attempt + 1) ~delay:wait;
                          let* () = C.Io.sleep t.client wait in
                          step ~sent:(sent || e.sent) ~via ~redirects_left
                            ~attempt:(attempt + 1) ~meth ~url ~headers ~body)))
        in
        step ~sent:false ~via:Call ~redirects_left:t.redirects.max ~attempt:0
          ~meth ~url:initial_url ~headers:initial_headers ~body:initial_body

  let with_response t ?(query = []) ?(headers = []) ?(body = Empty)
      ?start_timeout ?attempt_timeout ?headers_timeout ?response_timeout
      ?read_timeout ?total_timeout ?idempotent ?decompress meth target f =
    releasing t body @@ fun ~release body ->
    let setup =
      setup_call t ~query ~headers ~body ~headers_timeout ~total_timeout ~target
    in
    run t ?idempotent ~release
      ~exchange:
        (scoped t ?start_timeout ?attempt_timeout ?response_timeout
           ?read_timeout ?decompress ()) meth setup
      (fun ~described:_ ~pre:_ ~prepared:_ resp -> f resp)

  let send t ?(query = []) ?(headers = []) ?(body = Empty) ?start_timeout
      ?attempt_timeout ?headers_timeout ?response_timeout ?read_timeout
      ?total_timeout ?idempotent ?decompress meth target =
    releasing t body @@ fun ~release body ->
    let setup =
      setup_call t ~query ~headers ~body ~headers_timeout ~total_timeout ~target
    in
    run t ?idempotent ~release
      ~exchange:
        (handed_over t ?start_timeout ?attempt_timeout ?response_timeout
           ?read_timeout ?decompress ()) meth setup
      (fun ~described:_ ~pre:_ ~prepared:_ resp -> return (Ok resp))

  let buffered ?max (resp : response) =
    let* body = C.Body.to_string ?max resp.body in
    return (Result.map (fun body -> { resp with body }) body)

  let has_private_cc headers =
    List.exists
      (fun cc ->
        List.exists
          (fun d ->
            let d = String.lowercase_ascii (String.trim d) in
            d = "private" || String.starts_with ~prefix:"private=" d)
          (String.split_on_char ',' cc))
      (Headers.get_all headers "cache-control")

  let vary_names headers =
    List.concat_map
      (fun v ->
        List.filter_map
          (fun s ->
            let s = String.lowercase_ascii (String.trim s) in
            if s = "" then None else Some s)
          (String.split_on_char ',' v))
      (Headers.get_all headers "vary")

  (* Reuse the same setup so the cache lookup and any preparation count
     towards the call's original time budget. *)
  let request t ?(query = []) ?(headers = []) ?(body = Empty) ?start_timeout
      ?attempt_timeout ?headers_timeout ?response_timeout ?read_timeout
      ?total_timeout ?idempotent ?decompress ?max meth target =
    releasing t body @@ fun ~release body ->
    let setup =
      setup_call t ~query ~headers ~body ~headers_timeout ~total_timeout ~target
    in
    match setup with
    | Error _ as e -> return e
    | Ok (url', headers', _, _, remaining_budget, limit) -> (
        let cache =
          match (meth, body) with
          | `GET, Empty when not (Conditional.revalidates headers') -> t.cache
          | _ -> None
        in
        match cache with
        | None ->
            run t ?idempotent ~release
              ~exchange:
                (scoped t ?start_timeout ?attempt_timeout ?response_timeout
                   ?read_timeout ?decompress ()) meth setup
              (fun ~described:_ ~pre:_ ~prepared:_ resp -> buffered ?max resp)
        | Some cache -> (
            (* Resolve [`Bearer_provider] before computing [Cache.key] so users
               with different bearer tokens never share a cache entry. *)
            let* resolved_auth =
              match t.auth with
              | Some (`Bearer_provider token)
                when trusted t url'
                     && not (Headers.mem headers' "authorization") -> (
                  let fetch () =
                    let* tok = token () in
                    return (Some (Auth.bearer tok))
                  in
                  match remaining_budget () with
                  | Some d when d <= 0. -> return `Timeout
                  | Some d when d < 1e9 -> C.Io.with_timeout t.client d fetch
                  | _ ->
                      let* v = fetch () in
                      return (`Ok v))
              | _ -> return (`Ok None)
            in
            match resolved_auth with
            | `Timeout -> return (timeout_error ~limit ~sent:false)
            | `Ok for_auth ->
                (* The jar's cookies tell users apart as credentials do. *)
                let for_cookie = jar_cookie t ~url:url' in
                let cookie =
                  match for_cookie with
                  | Some c -> [ ("cookie", c) ]
                  | None -> []
                in
                let auth_hdr =
                  match for_auth with
                  | Some a -> [ ("authorization", a) ]
                  | None -> []
                in
                let key = Cache.key ~url:url' (headers' @ auth_hdr @ cookie) in
                (* A [prepare] hook may add credentials that the key cannot
                   hold, as a signer's change at each attempt: then only an
                   [ETag] says that a 304 is about the same representation, and
                   responses that [Vary] on headers mutated by [prepare] or
                   declare [Cache-Control: private] are not cached. *)
                let names_version headers =
                  Option.is_none t.prepare
                  || Option.is_some (Headers.get headers "etag")
                in
                let keep ~(pre : request) ~(prepared : request)
                    (resp : response) =
                  let vnames = vary_names resp.headers in
                  let varies_on_prepared =
                    Option.is_some t.prepare
                    && (List.exists
                          (fun h ->
                            Headers.get_all prepared.headers h
                            <> Headers.get_all pre.headers h)
                          vnames
                       || has_private_cc resp.headers
                          && prepared.headers <> pre.headers)
                  in
                  Conditional.storable ~status:resp.status resp.headers
                  && (not (List.mem "*" vnames))
                  && (not varies_on_prepared) && names_version resp.headers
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
                run t ?idempotent
                  ~conditional:{ for_cookie; for_auth; validators } ~release
                  ~exchange:
                    (scoped t ?start_timeout ?attempt_timeout ?response_timeout
                       ?read_timeout ?decompress ()) meth setup
                  (fun ~described ~pre ~prepared resp ->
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
                        return
                          (Ok
                             {
                               status = e.status;
                               headers = e.headers;
                               body = e.body;
                               url = resp.url;
                             })
                    | _ ->
                        let* res = buffered ?max resp in
                        (match res with
                        | Ok { body; _ }
                          when described && keep ~pre ~prepared resp ->
                            Cache.add cache key
                              {
                                status = resp.status;
                                headers = resp.headers;
                                body;
                              }
                        | _ -> ());
                        return res)))

  (* ws and wss are http and https, for the request that switches. *)
  let http_url url =
    let after scheme =
      let n = String.length scheme in
      if
        String.length url >= n
        && String.lowercase_ascii (String.sub url 0 n) = scheme
      then Some (String.sub url n (String.length url - n))
      else None
    in
    match (after "ws://", after "wss://") with
    | Some rest, _ -> "http://" ^ rest
    | _, Some rest -> "https://" ^ rest
    | None, None -> url

  let upgrade t ?(query = []) ?(headers = []) ?start_timeout ?attempt_timeout
      ?headers_timeout ?response_timeout ?read_timeout ~protocol meth target =
    match
      setup_call t ~query ~headers ~body:Empty ~headers_timeout
        ~total_timeout:None ~target:(http_url target)
    with
    | Error (`Http e) -> return (Error e)
    | Ok (initial_url, headers, body, _, remaining_budget, limit) -> (
        let timeout () =
          Error
            {
              Httpc.Client.sent = false;
              reused = false;
              reason = `Timeout { phase = `Prepare; limit };
            }
        in
        let* prepared =
          prepare_attempt t ~initial_url ~via:Call ~attempt:0 ~meth
            ~url:initial_url ~headers ~body ~conditional:None ~remaining_budget
        in
        match (prepared, remaining_budget ()) with
        | `Timeout, _ -> return (timeout ())
        | _, Some d when d <= 0. -> return (timeout ())
        | `Ok (_, (prepared : request), _), headers_timeout ->
            let* r =
              C.upgrade t.client ?start_timeout ?attempt_timeout
                ?headers_timeout ?response_timeout ?read_timeout
                ~headers:prepared.headers ~protocol prepared.meth prepared.url
            in
            let received status headers =
              store_cookies t ~url:prepared.url headers;
              notify_response t ~status ~headers
            in
            (match r with
            | Error _ -> ()
            | Ok (`Upgraded u) -> (
                try received 101 (C.Upgraded.headers u)
                with e ->
                  C.Upgraded.close u;
                  raise e)
            | Ok (`Response (resp : C.response)) -> (
                try received resp.status resp.headers
                with e ->
                  C.Body.abort resp.body;
                  raise e));
            return r)

  let header (resp : _ response_of) name = Headers.get resp.headers name

  let content_type (resp : _ response_of) =
    match Headers.get resp.headers "content-type" with
    | Some v -> Media_type.parse v
    | None -> None

  let links (resp : _ response_of) =
    List.concat_map Link.parse (Headers.get_all resp.headers "link")
end
