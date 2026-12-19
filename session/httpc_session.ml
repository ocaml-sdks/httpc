open Navette_kit

module Make (C : Httpc.Client.S) = struct
  let return = C.Io.return
  let ( let* ) = C.Io.bind

  type prepared_body =
    [ `Empty
    | `String of string
    | `Stream of int64 option * (unit -> string option C.io) ]

  type request = {
    meth : Httpc.Client.meth;
    url : string;
    headers : (string * string) list;
    body : prepared_body;
  }

  type t = {
    client : C.t;
    base_url : string option;
    headers : Headers.t;
    auth : [ `Basic of string * string | `Bearer of string ] option;
    cookies : Cookie.Jar.jar option;
    redirects : Redirect.policy;
    retries : int;
    retry_base : float;
    retry_cap : float;
    jitter : (float -> float) option;
    now : unit -> float;
    boundary : unit -> string;
    custom_boundary : bool;
    prepare : (request -> request C.io) option;
  }

  let make_default_boundary () =
    let rng = Random.State.make_self_init () in
    let hex = "0123456789abcdef" in
    fun () ->
      let b = Bytes.create 32 in
      Bytes.blit_string "----Navette" 0 b 0 11;
      for i = 11 to 31 do
        Bytes.unsafe_set b i (String.unsafe_get hex (Random.State.int rng 16))
      done;
      Bytes.unsafe_to_string b

  let create ?base_url ?(headers = []) ?auth ?cookies
      ?(redirects = Redirect.default) ?(retries = 2) ?(retry_base = 0.5)
      ?(retry_cap = 30.) ?jitter ?(now = Unix.gettimeofday) ?boundary ?prepare
      client =
    if redirects.max < 0 then
      invalid_arg "Httpc_session.create: redirects.max must be non-negative";
    if retries < 0 then
      invalid_arg "Httpc_session.create: retries must be non-negative";
    if (not (Float.is_finite retry_base)) || retry_base < 0. then
      invalid_arg
        "Httpc_session.create: retry_base must be finite and non-negative";
    if (not (Float.is_finite retry_cap)) || retry_cap < 0. || retry_cap >= 1e9
    then
      invalid_arg
        "Httpc_session.create: retry_cap must be finite, non-negative, and < \
         1e9";
    let custom_boundary, boundary =
      match boundary with
      | Some b -> (true, b)
      | None -> (false, make_default_boundary ())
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
      jitter;
      now;
      boundary;
      custom_boundary;
      prepare;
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
    | `Too_many_redirects url -> "too many redirects (last target: " ^ url ^ ")"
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
     before [prepare] runs. *)
  let finalize_headers_for_prepare ~meth ~url ~body headers =
    let headers =
      (headers |> fun h -> Headers.remove h "content-length") |> fun h ->
      Headers.remove h "transfer-encoding"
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

  let retryable_reason = function
    | `Url _ | `Invalid_request _ -> false
    | _ -> true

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

  let request t ?(query = []) ?(headers = []) ?(body = Empty) ?timeout
      ?decompress meth target f =
    (match timeout with
    | Some d when (not (Float.is_finite d)) || d < 0. ->
        invalid_arg
          "Httpc_session.request: timeout must be finite and non-negative"
    | _ -> ());
    let start_mono = C.Io.now () in
    let remaining_timeout () =
      match timeout with
      | None -> None
      | Some d ->
          let elapsed = C.Io.now () -. start_mono in
          Some (Float.max 0. (d -. elapsed))
    in
    match resolve_url t target with
    | Error _ ->
        return
          (Error
             (`Http
                {
                  Httpc.Client.sent = false;
                  reused = false;
                  reason = `Invalid_request "cannot resolve URL";
                }))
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
          let h =
            match t.auth with
            | None -> h
            | Some (`Basic (user, password)) ->
                Headers.with_defaults
                  ~defaults:[ ("Authorization", Auth.basic ~user ~password) ]
                  h
            | Some (`Bearer tok) ->
                Headers.with_defaults
                  ~defaults:[ ("Authorization", Auth.bearer tok) ]
                  h
          in
          Headers.with_defaults ~defaults:t.headers h
        in
        let rec step ~redirects_left ~attempt ~meth ~url ~headers ~body =
          let attempt_timeout = remaining_timeout () in
          match attempt_timeout with
          | Some rem when rem <= 0. ->
              return
                (Error
                   (`Http
                      {
                        Httpc.Client.sent = false;
                        reused = false;
                        reason = `Timeout;
                      }))
          | _ -> (
              let hdrs_with_cookies =
                match t.cookies with
                | None -> headers
                | Some jar -> (
                    match Cookie.Jar.header jar ~now:(t.now ()) ~url with
                    | None -> headers
                    | Some cookie_val ->
                        if Headers.mem headers "cookie" then headers
                        else Headers.add headers "Cookie" cookie_val)
              in
              let pre =
                {
                  meth;
                  url;
                  headers =
                    finalize_headers_for_prepare ~meth ~url ~body
                      hdrs_with_cookies;
                  body;
                }
              in
              let* prepared =
                match t.prepare with Some p -> p pre | None -> return pre
              in
              let attempt_timeout = remaining_timeout () in
              match attempt_timeout with
              | Some rem when rem <= 0. ->
                  return
                    (Error
                       (`Http
                          {
                            Httpc.Client.sent = false;
                            reused = false;
                            reason = `Timeout;
                          }))
              | _ -> (
                  let c_req : C.request =
                    {
                      meth = prepared.meth;
                      url = prepared.url;
                      headers = prepared.headers;
                      body = to_client_body prepared.body;
                    }
                  in
                  let* outcome =
                    C.with_response t.client ?timeout:attempt_timeout
                      ?decompress c_req (fun (resp : C.response) ->
                        (match t.cookies with
                        | Some jar ->
                            Cookie.Jar.store jar ~now:(t.now ())
                              ~url:prepared.url resp.headers
                        | None -> ());
                        let redir_decision =
                          if t.redirects.max = 0 then Ok None
                          else
                            let redir_req : prepared_body Redirect.request =
                              {
                                meth = prepared.meth;
                                url = prepared.url;
                                headers;
                                body =
                                  (match body with
                                  | `Empty -> None
                                  | b -> Some b);
                              }
                            in
                            Redirect.next t.redirects redir_req
                              ~status:resp.status ~headers:resp.headers
                        in
                        match redir_decision with
                        | Error `Downgrade ->
                            return
                              (`Done
                                 (Error
                                    (`Redirect_refused
                                       "https-to-http downgrade refused")))
                        | Error (`Bad_location loc) ->
                            return
                              (`Done
                                 (Error
                                    (`Redirect_refused
                                       ("bad Location header: " ^ loc))))
                        | Ok (Some next_req) ->
                            if redirects_left <= 0 then
                              return
                                (`Done
                                   (Error (`Too_many_redirects next_req.url)))
                            else
                              let next_body =
                                Option.value next_req.body ~default:`Empty
                              in
                              if is_stream next_body then
                                return
                                  (`Done
                                     (Error
                                        (`Redirect_refused
                                           "cannot redirect a streamed request \
                                            body")))
                              else return (`Redirect (next_req, next_body))
                        | Ok None ->
                            let is_retryable_status =
                              (resp.status = 429 || resp.status = 503)
                              && attempt < t.retries
                              && Method.is_idempotent prepared.meth
                              && not (is_stream body)
                            in
                            if is_retryable_status then
                              let ra =
                                match
                                  Headers.get resp.headers "retry-after"
                                with
                                | Some v -> Date.retry_after ~now:(t.now ()) v
                                | None -> None
                              in
                              let wait =
                                Retry.delay ?jitter:t.jitter ?retry_after:ra
                                  ~base:t.retry_base ~cap:t.retry_cap attempt
                              in
                              let within_budget =
                                Float.is_finite wait && wait <= t.retry_cap
                                &&
                                match remaining_timeout () with
                                | None -> true
                                | Some rem -> wait < rem
                              in
                              if within_budget then return (`Retry wait)
                              else
                                let* v =
                                  f
                                    {
                                      status = resp.status;
                                      headers = resp.headers;
                                      body = resp.body;
                                      url = prepared.url;
                                    }
                                in
                                return (`Done (Ok v))
                            else
                              let* v =
                                f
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
                      step ~redirects_left:(redirects_left - 1) ~attempt:0
                        ~meth:next_req.meth ~url:next_req.url
                        ~headers:next_req.headers ~body:next_body
                  | Ok (`Retry wait) ->
                      let* () = C.Io.sleep t.client wait in
                      step ~redirects_left ~attempt:(attempt + 1) ~meth ~url
                        ~headers ~body
                  | Error e ->
                      let can_retry =
                        ((not e.sent) || e.reason = `Refused)
                        && retryable_reason e.reason && attempt < t.retries
                        && not (is_stream body)
                      in
                      if not can_retry then return (Error (`Http e))
                      else
                        let wait =
                          Retry.backoff ?jitter:t.jitter ~base:t.retry_base
                            ~cap:t.retry_cap attempt
                        in
                        let within_budget =
                          Float.is_finite wait && wait <= t.retry_cap
                          &&
                          match remaining_timeout () with
                          | None -> true
                          | Some rem -> wait < rem
                        in
                        if not within_budget then return (Error (`Http e))
                        else
                          let* () = C.Io.sleep t.client wait in
                          step ~redirects_left ~attempt:(attempt + 1) ~meth ~url
                            ~headers ~body))
        in
        step ~redirects_left:t.redirects.max ~attempt:0 ~meth ~url:initial_url
          ~headers:initial_headers ~body:initial_body

  let get_string t ?query ?headers ?max ?timeout url =
    let* res =
      request t ?query ?headers ?timeout `GET url (fun resp ->
          let* body = C.Body.to_string ?max resp.body in
          return (resp.status, body))
    in
    match res with
    | Error _ as e -> return e
    | Ok (status, Ok s) -> return (Ok (status, s))
    | Ok (_, Error e) -> return (Error (`Http e))

  let post_json t ?query ?headers ?max ?timeout url json =
    let* res =
      request t ?query ?headers ~body:(Json json) ?timeout `POST url
        (fun resp ->
          let* body = C.Body.to_string ?max resp.body in
          return (resp.status, body))
    in
    match res with
    | Error _ as e -> return e
    | Ok (status, Ok s) -> return (Ok (status, s))
    | Ok (_, Error e) -> return (Error (`Http e))

  let header resp name = Headers.get resp.headers name

  let content_type resp =
    match Headers.get resp.headers "content-type" with
    | Some v -> Media_type.parse v
    | None -> None

  let links resp =
    List.concat_map Link.parse (Headers.get_all resp.headers "link")
end
