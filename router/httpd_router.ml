open Navette_kit

module Make (S : Httpd.Server.S) = struct
  let return = S.Io.return
  let ( let* ) = S.Io.bind

  (* The path and the query of a target in absolute form ("GET
     http://host/path"), as a client sends it to a proxy, and which a server
     must take too (RFC 9112 §3.2.2). *)
  let origin_form target =
    if target = "" || target.[0] = '/' then target
    else match Url.parse target with Ok u -> u.target | Error _ -> target

  module Req = struct
    type t = {
      raw : S.request;
      params : (string * string) list;
      path : string;
      query : (string * string) list Lazy.t;
    }

    let of_request ?(params = []) (raw : S.request) =
      let path, _ = Query.split_target (origin_form raw.target) in
      let query = lazy (Query.of_target raw.target) in
      { raw; params; path; query }

    let raw t = t.raw
    let meth t = t.raw.meth
    let target t = t.raw.target
    let path t = t.path
    let params t = t.params
    let param t name = List.assoc_opt name t.params
    let query_params t = Lazy.force t.query
    let query t name = List.assoc_opt name (Lazy.force t.query)

    let query_all t name =
      List.filter_map
        (fun (k, v) -> if k = name then Some v else None)
        (Lazy.force t.query)

    let headers t = t.raw.headers
    let header t name = Headers.get t.raw.headers name

    let media_type t =
      match Headers.get t.raw.headers "content-type" with
      | Some ct -> Media_type.parse ct
      | None -> None

    let cookies t =
      List.concat_map Cookie.parse_header
        (Headers.get_all t.raw.headers "cookie")

    let cookie t name = List.assoc_opt name (cookies t)

    let bearer_token t =
      match Headers.get t.raw.headers "authorization" with
      | Some v -> Auth.parse_bearer v
      | None -> None

    let basic_auth t =
      match Headers.get t.raw.headers "authorization" with
      | Some v -> Auth.parse_basic v
      | None -> None

    let find key t = Httpd.Server.Context.find key t.raw.context
    let body_string ?(max = 1024 * 1024) t = S.Body.to_string ~max t.raw.body

    let body_form ?(max = 1024 * 1024) t =
      match media_type t with
      | Some mt
        when mt.typ = "application" && mt.subtype = "x-www-form-urlencoded" -> (
          let* res = S.Body.to_string ~max t.raw.body in
          match res with
          | Error e -> return (Error (`Body e))
          | Ok s -> (
              match Form.decode s with
              | Some fields -> return (Ok fields)
              | None -> return (Error `Malformed)))
      | _ -> return (Error `Bad_media_type)

    let body_multipart ?(max = 10 * 1024 * 1024) t =
      match Headers.get t.raw.headers "content-type" with
      | None -> return (Error `Bad_media_type)
      | Some ct -> (
          match Multipart.boundary_of_content_type ct with
          | None -> return (Error `Bad_media_type)
          | Some boundary -> (
              let* res = S.Body.to_string ~max t.raw.body in
              match res with
              | Error e -> return (Error (`Body e))
              | Ok body -> (
                  match Multipart.parse ~boundary body with
                  | Ok parts -> return (Ok parts)
                  | Error m -> return (Error (`Malformed m)))))

    let fold_multipart ?(max = 10 * 1024 * 1024) t ~init f =
      match
        Option.bind
          (Headers.get t.raw.headers "content-type")
          Multipart.boundary_of_content_type
      with
      | None -> return (Error `Bad_media_type)
      | Some boundary ->
          let body = t.raw.body in
          S.Body.set_limit body max;
          let parser = Multipart.Parser.create ~boundary () in
          let malformed m =
            S.Body.abort body;
            return (Error (`Malformed m))
          in
          let rec events acc = function
            | [] -> return acc
            | e :: rest ->
                let* acc = f acc e in
                events acc rest
          in
          let rec loop acc =
            let* piece = S.Body.next body in
            match piece with
            | Error e -> return (Error (`Body e))
            | Ok None -> (
                match Multipart.Parser.finish parser with
                | Ok () -> return (Ok acc)
                | Error m -> return (Error (`Malformed m)))
            | Ok (Some s) -> (
                match Multipart.Parser.feed parser s with
                | Error m -> malformed m
                | Ok l ->
                    let* acc = events acc l in
                    loop acc)
          in
          loop init
  end

  module Resp = struct
    let with_default_ct ct headers =
      Headers.with_defaults ~defaults:[ ("content-type", ct) ] headers

    let text ?(status = 200) ?(headers = []) body =
      S.response
        ~headers:(with_default_ct "text/plain; charset=utf-8" headers)
        status (String body)

    let html ?(status = 200) ?(headers = []) body =
      S.response
        ~headers:(with_default_ct "text/html; charset=utf-8" headers)
        status (String body)

    let json ?(status = 200) ?(headers = []) body =
      S.response
        ~headers:(with_default_ct "application/json; charset=utf-8" headers)
        status (String body)

    let bytes ?(status = 200) ?(content_type = "application/octet-stream")
        ?(headers = []) body =
      S.response
        ~headers:(with_default_ct content_type headers)
        status (String body)

    let empty ?(status = 204) ?(headers = []) () =
      S.response ~headers status Empty

    let redirect ?(status = 302) ?(headers = []) location =
      if not (Headers.is_value location) then
        invalid_arg "Httpd_router.Resp.redirect: invalid Location header value";
      S.response ~headers:(Headers.set headers "location" location) status Empty

    let not_found ?(headers = []) ?(body = "Not Found") () =
      text ~status:404 ~headers body

    let method_not_allowed ~allow ?(headers = []) () =
      let allow_val = String.concat ", " (List.map Method.to_string allow) in
      text ~status:405
        ~headers:(Headers.set headers "allow" allow_val)
        "Method Not Allowed"

    let with_header name value (resp : S.response) =
      { resp with headers = Headers.set resp.headers name value }

    let add_header name value (resp : S.response) =
      { resp with headers = Headers.add resp.headers name value }

    let with_cookie ?max_age ?expires ?domain ?path ?secure ?http_only
        ?same_site name value resp =
      let sc =
        Cookie.set_cookie ?max_age ?expires ?domain ?path ?secure ?http_only
          ?same_site name value
      in
      add_header "set-cookie" sc resp

    let clear_cookie ?domain ?path ?secure ?http_only ?same_site name resp =
      with_cookie ~max_age:0 ~expires:0. ?domain ?path ?secure ?http_only
        ?same_site name "" resp

    let with_content_disposition v resp =
      with_header "content-disposition" v resp

    let with_etag v resp = with_header "etag" v resp
    let with_links links resp = with_header "link" (Link.to_string links) resp
  end

  module Middleware = struct
    type t = S.handler -> S.handler

    let apply mws handler = List.fold_right (fun mw h -> mw h) mws handler

    let compress ?level ?min_size ?encoders =
      S.compress ?level ?min_size ?encoders

    let default_headers defaults handler req =
      let* (resp : S.response) = handler req in
      return
        { resp with headers = Headers.with_defaults ~defaults resp.headers }

    let add_vary tokens headers =
      let existing_headers = Headers.get_all headers "vary" in
      let existing_tokens =
        List.concat_map
          (fun v ->
            List.filter_map
              (fun s ->
                let s = String.trim s in
                if s = "" then None else Some s)
              (String.split_on_char ',' v))
          existing_headers
      in
      let has_star = List.exists (fun s -> s = "*") existing_tokens in
      if has_star then headers
      else
        let existing_lc = List.map String.lowercase_ascii existing_tokens in
        let missing =
          List.filter
            (fun t -> not (List.mem (String.lowercase_ascii t) existing_lc))
            tokens
        in
        match missing with
        | [] -> headers
        | _ ->
            Headers.set headers "vary"
              (String.concat ", " (existing_tokens @ missing))

    let cors ?(origins = `Any)
        ?(methods = [ `GET; `HEAD; `POST; `PUT; `PATCH; `DELETE ])
        ?(headers = []) ?(expose_headers = []) ?(credentials = false) ?max_age
        () =
      if credentials && origins = `Any then
        invalid_arg
          "Httpd_router.Middleware.cors: credentials:true requires an explicit \
           `List origin allowlist";
      (match max_age with
      | Some n when n < 0 ->
          invalid_arg "Httpd_router.Middleware.cors: max_age must be >= 0"
      | _ -> ());
      (match origins with
      | `Any -> ()
      | `List os ->
          List.iter
            (fun o ->
              if o = "" || not (Headers.is_value o) then
                invalid_arg
                  (Printf.sprintf
                     "Httpd_router.Middleware.cors: invalid origin %S" o))
            os);
      List.iter
        (fun h ->
          if not (Headers.is_name h) then
            invalid_arg
              (Printf.sprintf
                 "Httpd_router.Middleware.cors: invalid header name %S" h))
        headers;
      List.iter
        (fun h ->
          if not (Headers.is_name h) then
            invalid_arg
              (Printf.sprintf
                 "Httpd_router.Middleware.cors: invalid expose_header %S" h))
        expose_headers;
      let vary_origin = origins <> `Any in
      fun handler (req : S.request) ->
        match Headers.get req.headers "origin" with
        | None ->
            let* (resp : S.response) = handler req in
            if vary_origin then
              return { resp with headers = add_vary [ "Origin" ] resp.headers }
            else
              let hs =
                Headers.set resp.headers "access-control-allow-origin" "*"
              in
              let hs =
                if expose_headers = [] then hs
                else
                  Headers.set hs "access-control-expose-headers"
                    (String.concat ", " expose_headers)
              in
              return { resp with headers = hs }
        | Some origin -> (
            let allowed_origin =
              match origins with
              | `Any -> Some "*"
              | `List allowed ->
                  if List.mem origin allowed then Some origin else None
            in
            let is_preflight =
              Method.to_string req.meth = "OPTIONS"
              && Headers.mem req.headers "access-control-request-method"
            in
            match allowed_origin with
            | None ->
                if is_preflight then
                  let hs = if vary_origin then [ ("vary", "Origin") ] else [] in
                  return (Resp.empty ~status:403 ~headers:hs ())
                else
                  let* (resp : S.response) = handler req in
                  if vary_origin then
                    return
                      { resp with headers = add_vary [ "Origin" ] resp.headers }
                  else return resp
            | Some ao ->
                let add_common hs =
                  let hs = Headers.set hs "access-control-allow-origin" ao in
                  let hs =
                    if credentials then
                      Headers.set hs "access-control-allow-credentials" "true"
                    else hs
                  in
                  if vary_origin || ao <> "*" then add_vary [ "Origin" ] hs
                  else hs
                in
                if is_preflight then
                  let hs = add_common [] in
                  let preflight_vary =
                    let base = [ "Access-Control-Request-Method" ] in
                    if headers = [] then
                      base @ [ "Access-Control-Request-Headers" ]
                    else base
                  in
                  let hs = add_vary preflight_vary hs in
                  let hs =
                    Headers.set hs "access-control-allow-methods"
                      (String.concat ", " (List.map Method.to_string methods))
                  in
                  let allow_hdrs =
                    match headers with
                    | [] -> (
                        let req_hdrs =
                          Headers.get_all req.headers
                            "access-control-request-headers"
                          |> List.concat_map (String.split_on_char ',')
                          |> List.filter_map (fun s ->
                              let s = String.trim s in
                              if Headers.is_name s then Some s else None)
                        in
                        match req_hdrs with
                        | [] -> None
                        | hs -> Some (String.concat ", " hs))
                    | hs -> Some (String.concat ", " hs)
                  in
                  let hs =
                    match allow_hdrs with
                    | Some v -> Headers.set hs "access-control-allow-headers" v
                    | None -> hs
                  in
                  let hs =
                    match max_age with
                    | Some s ->
                        Headers.set hs "access-control-max-age"
                          (string_of_int s)
                    | None -> hs
                  in
                  return (Resp.empty ~status:204 ~headers:hs ())
                else
                  let* (resp : S.response) = handler req in
                  let hs = add_common resp.headers in
                  let hs =
                    match expose_headers with
                    | [] -> hs
                    | es ->
                        Headers.set hs "access-control-expose-headers"
                          (String.concat ", " es)
                  in
                  return { resp with headers = hs })

    let require_https ?(is_secure = fun (req : S.request) -> req.https)
        ?(on_refused = fun _ -> return ()) () handler req =
      if is_secure req then handler req
      else
        (* The same answer whether the request has credentials or not, and
           whether they are valid or not (RFC 10095 §2.4). *)
        let* () = on_refused req in
        return (Resp.text ~status:403 "HTTPS required")

    (* The request, with what [check] said of its user. *)
    let identified key user (req : S.request) =
      { req with context = Httpd.Server.Context.add key user req.context }

    let basic_auth_as ?is_secure ~realm ~check key =
      let protect = require_https ?is_secure () in
      let chall =
        Auth.challenge_to_string
          { scheme = "basic"; params = [ ("realm", realm) ] }
      in
      let unauthorized () =
        return
          (Resp.text ~status:401
             ~headers:[ ("www-authenticate", chall) ]
             "Unauthorized")
      in
      fun handler ->
        protect (fun (req : S.request) ->
            match Headers.get req.headers "authorization" with
            | None -> unauthorized ()
            | Some v -> (
                match Auth.parse_basic v with
                | None -> unauthorized ()
                | Some (user, password) -> (
                    let* who = check ~user ~password in
                    match who with
                    | Some who -> handler (identified key who req)
                    | None -> unauthorized ())))

    let bearer_auth_as ?is_secure ?realm ~check key =
      let protect = require_https ?is_secure () in
      let params = match realm with Some r -> [ ("realm", r) ] | None -> [] in
      let chall = Auth.challenge_to_string { scheme = "bearer"; params } in
      let unauthorized () =
        return
          (Resp.text ~status:401
             ~headers:[ ("www-authenticate", chall) ]
             "Unauthorized")
      in
      fun handler ->
        protect (fun (req : S.request) ->
            match Headers.get req.headers "authorization" with
            | None -> unauthorized ()
            | Some v -> (
                match Auth.parse_bearer v with
                | None -> unauthorized ()
                | Some token -> (
                    let* who = check token in
                    match who with
                    | Some who -> handler (identified key who req)
                    | None -> unauthorized ())))

    let accepted ok = if ok then Some () else None

    let basic_auth ?is_secure ~realm ~check =
      basic_auth_as ?is_secure ~realm
        ~check:(fun ~user ~password ->
          S.Io.map accepted (check ~user ~password))
        (Httpd.Server.Context.key ())

    let bearer_auth ?is_secure ?realm ~check =
      bearer_auth_as ?is_secure ?realm
        ~check:(fun token -> S.Io.map accepted (check token))
        (Httpd.Server.Context.key ())

    let recover on_exn handler req =
      S.Io.catch
        (fun () -> handler req)
        (function
          | (Out_of_memory | Stack_overflow) as e -> raise e | e -> on_exn req e)

    let max_body_size limit =
      if limit < 0 then
        invalid_arg
          "Httpd_router.Middleware.max_body_size: limit must be non-negative";
      let limit64 = Int64.of_int limit in
      fun handler (req : S.request) ->
        match Headers.get req.headers "content-length" with
        | Some v -> (
            match Int64.of_string_opt (String.trim v) with
            | Some n when n > limit64 ->
                return (Resp.text ~status:413 "Payload Too Large")
            | _ ->
                S.Body.set_limit req.body limit;
                handler req)
        | None ->
            S.Body.set_limit req.body limit;
            handler req

    let release_body (resp : S.response) =
      match resp.body with
      | Stream { release; _ } -> release ()
      | Empty | String _ | Upgrade _ -> ()

    let timeout
        ?(response = fun _ -> Resp.text ~status:503 "Service Unavailable") d =
      if not (d > 0. && d < 1e9) then
        invalid_arg
          "Httpd_router.Middleware.timeout: duration must be positive and < 1e9";
      fun handler (req : S.request) ->
        let late = ref false in
        let produced = ref None in
        let* r =
          S.Io.with_timeout req d (fun () ->
              let* (resp : S.response) = handler req in
              (* Async cannot cancel: the response may still come. *)
              if !late then release_body resp else produced := Some resp;
              return resp)
        in
        match r with
        | `Ok resp -> return resp
        | `Timeout ->
            late := true;
            Option.iter
              (fun resp ->
                produced := None;
                try release_body resp with _ -> ())
              !produced;
            return (response req)

    let logger log handler req =
      let t0 = S.Io.now () in
      let* resp = handler req in
      match log req resp (S.Io.now () -. t0) with
      | () -> return resp
      | exception e ->
          (* The server never receives this response. Preserve the logging
             error even if closing the discarded stream fails too. *)
          let bt = Printexc.get_raw_backtrace () in
          (try release_body resp with _ -> ());
          Printexc.raise_with_backtrace e bt

    let is_304_omitted name =
      match String.lowercase_ascii name with
      | "content-type" | "content-length" | "content-encoding"
      | "content-language" | "content-range" | "content-disposition"
      | "transfer-encoding" ->
          true
      | _ -> false

    let conditional handler (req : S.request) =
      let* (resp : S.response) = handler req in
      let m = Method.to_string req.meth in
      if (m <> "GET" && m <> "HEAD") || resp.status <> 200 then return resp
      else
        let not_modified =
          Conditional.not_modified
            ?etag:(Headers.get resp.headers "etag")
            ?last_modified:
              (Option.bind
                 (Headers.get resp.headers "last-modified")
                 Date.parse)
            req.headers
        in
        if not not_modified then return resp
        else
          let headers =
            List.filter (fun (n, _) -> not (is_304_omitted n)) resp.headers
          in
          (* The body is not sent: its stream will not be asked for more. *)
          release_body resp;
          return { resp with status = 304; headers; body = Empty }
  end

  type segment = Literal of string | Param of string | Wildcard of string
  type route_handler = Req.t -> S.response S.io

  (* A [scope]'s middleware, a record so that it can be told from another's by
     its address. *)
  type scope_mw = { wrap : Middleware.t }

  type leaf = {
    methods : Method.t list option; (* None = any method *)
    pattern : segment list;
    handler : route_handler;
    scopes : scope_mw list; (* the outermost first *)
    depths : int list;
        (* for each scope, the segments of [pattern] that are its prefix *)
  }

  type route = leaf list

  let decode_segment s =
    match Pct.decode s with
    | Some v when not (String.contains v '\000') -> Some v
    | _ -> None

  (* Literals are compared decoded, on both sides: "/%61dmin" is "/admin"
     (RFC 3986 §6.2.2.2). It would otherwise miss the route, and the
     middleware of its scope, and reach a wildcard that decodes it. *)
  let literal_value s = Option.value (decode_segment s) ~default:s

  let parse_pattern pat =
    let pat =
      if String.length pat > 0 && pat.[0] = '/' then
        String.sub pat 1 (String.length pat - 1)
      else pat
    in
    if pat = "" then []
    else
      let raw = String.split_on_char '/' pat in
      let rec go = function
        | [] -> []
        | [ s ] when String.length s > 1 && s.[0] = '*' ->
            [ Wildcard (String.sub s 1 (String.length s - 1)) ]
        | s :: _ when String.length s > 1 && s.[0] = '*' ->
            invalid_arg
              "Httpd_router.route: wildcard segment must be last in pattern"
        | s :: rest when String.length s > 1 && s.[0] = ':' ->
            Param (String.sub s 1 (String.length s - 1)) :: go rest
        | s :: rest -> Literal (literal_value s) :: go rest
      in
      go raw

  let route methods pattern handler =
    [
      {
        methods = Some methods;
        pattern = parse_pattern pattern;
        handler;
        scopes = [];
        depths = [];
      };
    ]

  let get p h = route [ `GET ] p h
  let head p h = route [ `HEAD ] p h
  let post p h = route [ `POST ] p h
  let put p h = route [ `PUT ] p h
  let patch p h = route [ `PATCH ] p h
  let delete p h = route [ `DELETE ] p h
  let options p h = route [ `OPTIONS ] p h

  let any p h =
    [
      {
        methods = None;
        pattern = parse_pattern p;
        handler = h;
        scopes = [];
        depths = [];
      };
    ]

  let trim_trailing_slashes s =
    let rec go n = if n > 0 && s.[n - 1] = '/' then go (n - 1) else n in
    let n = go (String.length s) in
    if n = String.length s then s else String.sub s 0 n

  let scope ?(middlewares = []) prefix routes =
    let prefix_segs = parse_pattern (trim_trailing_slashes prefix) in
    if List.exists (function Wildcard _ -> true | _ -> false) prefix_segs then
      invalid_arg "Httpd_router.scope: prefix cannot contain a wildcard segment";
    let n = List.length prefix_segs in
    let outer, depth =
      match middlewares with
      | [] -> ([], [])
      | mws -> ([ { wrap = Middleware.apply mws } ], [ n ])
    in
    List.map
      (fun leaf ->
        {
          leaf with
          pattern = prefix_segs @ leaf.pattern;
          scopes = outer @ leaf.scopes;
          depths = depth @ List.map (fun d -> d + n) leaf.depths;
        })
      (List.concat routes)

  let split_path path =
    let p =
      if String.length path > 0 && path.[0] = '/' then
        String.sub path 1 (String.length path - 1)
      else path
    in
    if p = "" then [] else String.split_on_char '/' p

  let decode_segments segs =
    let rec go acc = function
      | [] -> Some (String.concat "/" (List.rev acc))
      | s :: rest -> (
          match decode_segment s with
          | Some v -> go (v :: acc) rest
          | None -> None)
    in
    go [] segs

  let match_pattern pattern segs =
    let rec go acc pat segs =
      match (pat, segs) with
      | [], [] -> Some (List.rev acc)
      | [ Wildcard name ], rest -> (
          match decode_segments rest with
          | Some decoded -> Some (List.rev ((name, decoded) :: acc))
          | None -> None)
      | Literal l :: pr, s :: sr when l = literal_value s -> go acc pr sr
      | Param name :: pr, s :: sr when s <> "" -> (
          match decode_segment s with
          | Some v -> go ((name, v) :: acc) pr sr
          | None -> None)
      | _ -> None
    in
    go [] pattern segs

  let dedup_methods ms =
    let rec go acc = function
      | [] -> List.rev acc
      | m :: rest -> if List.mem m acc then go acc rest else go (m :: acc) rest
    in
    go [] ms

  (* The answer when the path matches, but no route has the method. *)
  let no_method ~allowed (req : S.request) =
    let allow =
      let ms = if List.mem `GET allowed then allowed @ [ `HEAD ] else allowed in
      dedup_methods (ms @ [ `OPTIONS ])
    in
    if Method.to_string req.meth = "OPTIONS" then
      let allow_val = String.concat ", " (List.map Method.to_string allow) in
      return (Resp.empty ~status:204 ~headers:[ ("allow", allow_val) ] ())
    else return (Resp.method_not_allowed ~allow ())

  (* Whether the first segments of [segs] match [prefix], a scope's. *)
  let rec match_prefix prefix segs =
    match (prefix, segs) with
    | [], _ -> true
    | Literal l :: pr, s :: sr when l = literal_value s -> match_prefix pr sr
    | Param _ :: pr, s :: sr when s <> "" && decode_segment s <> None ->
        match_prefix pr sr
    | _ -> false

  (* The scopes whose prefix the path is under, ranked by the deepest matched
     prefix first, then by the number of scopes, then registration order: they
     wrap [not_found]. *)
  let enclosing leaves segs =
    let rec chain pattern acc max_d scopes depths =
      match (scopes, depths) with
      | s :: scopes, d :: depths
        when match_prefix (List.filteri (fun i _ -> i < d) pattern) segs ->
          chain pattern (s :: acc) (max max_d d) scopes depths
      | _ -> (max_d, List.rev acc)
    in
    snd
      (List.fold_left
         (fun ((best_d, best_c) as best) leaf ->
           let d, c = chain leaf.pattern [] (-1) leaf.scopes leaf.depths in
           if c = [] then best
           else if
             best_c = [] || d > best_d
             || (d = best_d && List.compare_lengths c best_c > 0)
           then (d, c)
           else best)
         (-1, []) leaves)

  (* The [Allow] header is for the routes behind the same middleware: the
     answer goes through that one only, and must not tell of the others. *)
  let same_scopes a b = List.compare_lengths a b = 0 && List.for_all2 ( == ) a b

  (* What answers a request: the scopes to go through, then the handler, or
     [not_found] if no path matches. *)
  let find ~not_found leaves (req : S.request) =
    let path, _ = Query.split_target (origin_form req.target) in
    let segs = split_path path in
    let req_meth = Method.of_string (Method.to_string req.meth) in
    let found = ref None in
    let head_fallback = ref None in
    let first_scopes = ref None in
    let allowed = ref [] in
    List.iter
      (fun leaf ->
        match match_pattern leaf.pattern segs with
        | None -> ()
        | Some params -> (
            let scopes =
              match !first_scopes with
              | Some s -> s
              | None ->
                  first_scopes := Some leaf.scopes;
                  leaf.scopes
            in
            let this () =
              Some
                (leaf.scopes, fun r -> leaf.handler (Req.of_request ~params r))
            in
            match leaf.methods with
            | None ->
                (* HEAD goes where GET does: a catch-all does not take it from
                   a GET route registered before. *)
                if Option.is_none !found && Option.is_none !head_fallback then
                  found := this ()
            | Some ms ->
                let norm_ms =
                  List.map (fun m -> Method.of_string (Method.to_string m)) ms
                in
                if same_scopes leaf.scopes scopes then
                  allowed := !allowed @ norm_ms;
                if List.mem req_meth norm_ms then (
                  if Option.is_none !found then found := this ())
                else if req_meth = `HEAD && List.mem `GET norm_ms then
                  if Option.is_none !head_fallback then head_fallback := this ()
            ))
      leaves;
    match (!found, !head_fallback, !first_scopes) with
    | Some r, _, _ | None, Some r, _ -> r
    | None, None, Some scopes -> (scopes, no_method ~allowed:!allowed)
    | None, None, None ->
        (enclosing leaves segs, fun r -> not_found (Req.of_request r))

  let to_handler ?not_found routes =
    let leaves = List.concat routes in
    let not_found =
      match not_found with
      | Some nf -> nf
      | None -> fun _ -> return (Resp.not_found ())
    in
    (* Each scope's middleware is applied once, here, as [Middleware.apply]
       does, so that what it keeps between requests, such as the counters of a
       rate limiter, is shared by the scope's routes. The handler that it
       wraps must then find the route again, from the request alone, which the
       middleware may have changed. *)
    let handlers = ref [] in
    let rec go scopes last (req : S.request) =
      match scopes with
      | [] -> last req
      | scope :: _ -> (List.assq scope !handlers) req
    and inside scope (req : S.request) =
      let rec after = function
        | [] -> None
        | s :: rest -> if s == scope then Some rest else after rest
      in
      let scopes, last = find ~not_found leaves req in
      match after scopes with
      | Some rest -> go rest last req
      | None ->
          (* The middleware sent it out of the scope. *)
          not_found (Req.of_request req)
    in
    List.iter
      (fun leaf ->
        List.iter
          (fun scope ->
            if not (List.mem_assq scope !handlers) then
              handlers := (scope, scope.wrap (inside scope)) :: !handlers)
          leaf.scopes)
      leaves;
    fun req ->
      let scopes, last = find ~not_found leaves req in
      go scopes last req
end
