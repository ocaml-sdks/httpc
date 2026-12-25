(* RFC 6455 section 4 opening handshake helpers. *)

let magic_guid = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"

let b64_alphabet =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let base64_encode s =
  let len = String.length s in
  let out_len = (len + 2) / 3 * 4 in
  let out = Bytes.create out_len in
  let rec loop i j =
    if i >= len then ()
    else
      let b0 = Char.code (String.unsafe_get s i) in
      let has1 = i + 1 < len in
      let has2 = i + 2 < len in
      let b1 = if has1 then Char.code (String.unsafe_get s (i + 1)) else 0 in
      let b2 = if has2 then Char.code (String.unsafe_get s (i + 2)) else 0 in
      let n = (b0 lsl 16) lor (b1 lsl 8) lor b2 in
      Bytes.unsafe_set out j
        (String.unsafe_get b64_alphabet ((n lsr 18) land 63));
      Bytes.unsafe_set out (j + 1)
        (String.unsafe_get b64_alphabet ((n lsr 12) land 63));
      Bytes.unsafe_set out (j + 2)
        (if has1 then String.unsafe_get b64_alphabet ((n lsr 6) land 63)
         else '=');
      Bytes.unsafe_set out (j + 3)
        (if has2 then String.unsafe_get b64_alphabet (n land 63) else '=');
      loop (i + 3) (j + 4)
  in
  loop 0 0;
  Bytes.unsafe_to_string out

let b64_val = function
  | 'A' .. 'Z' as c -> Char.code c - Char.code 'A'
  | 'a' .. 'z' as c -> Char.code c - Char.code 'a' + 26
  | '0' .. '9' as c -> Char.code c - Char.code '0' + 52
  | '+' -> 62
  | '/' -> 63
  | _ -> -1

let trim_ows s =
  let len = String.length s in
  let is_ows = function ' ' | '\t' -> true | _ -> false in
  let i = ref 0 in
  while !i < len && is_ows (String.unsafe_get s !i) do
    incr i
  done;
  let j = ref len in
  while !j > !i && is_ows (String.unsafe_get s (!j - 1)) do
    decr j
  done;
  if !i = 0 && !j = len then s else String.sub s !i (!j - !i)

(* RFC 6455 section 4.1: Sec-WebSocket-Key is the base64 encoding of a
   randomly selected 16-byte value, so it is always 24 characters with two
   trailing '='. Its 128 bits fill 21 characters and the top 2 bits of
   character 21 (from 0), whose low 4 bits must then be 0. *)
let is_valid_key s =
  let s = trim_ows s in
  if String.length s <> 24 then false
  else if String.unsafe_get s 22 <> '=' || String.unsafe_get s 23 <> '=' then
    false
  else
    let rec check i =
      if i = 22 then true
      else
        let v = b64_val (String.unsafe_get s i) in
        if v < 0 then false
        else if i = 21 && v land 0x0f <> 0 then false
        else check (i + 1)
    in
    check 0

let generate_key ~rng =
  let bytes = rng 16 in
  if String.length bytes <> 16 then
    invalid_arg "Navette_ws: rng returned wrong number of bytes";
  base64_encode bytes

let accept_key key =
  let key = trim_ows key in
  base64_encode (Sha1.digest (key ^ magic_guid))

let header_has_token headers name token =
  let token = String.lowercase_ascii token in
  List.exists
    (fun v ->
      List.exists
        (fun part -> String.lowercase_ascii (trim_ows part) = token)
        (String.split_on_char ',' v))
    (Navette_kit.Headers.get_all headers name)

let parse_protocols values =
  let seen = Hashtbl.create 8 in
  let rec parse_parts acc = function
    | [] -> Ok acc
    | raw :: rest ->
        let tok = trim_ows raw in
        if tok = "" || not (Navette_kit.Headers.is_name tok) then
          Error "invalid Sec-WebSocket-Protocol token"
        else if Hashtbl.mem seen tok then
          Error "duplicate Sec-WebSocket-Protocol token"
        else (
          Hashtbl.add seen tok ();
          parse_parts (tok :: acc) rest)
  in
  let rec parse_headers acc = function
    | [] -> Ok (List.rev acc)
    | v :: rest -> (
        match parse_parts acc (String.split_on_char ',' v) with
        | Error _ as e -> e
        | Ok acc -> parse_headers acc rest)
  in
  parse_headers [] values

let validate_client_protocols protocols =
  let seen = Hashtbl.create (List.length protocols) in
  List.iter
    (fun p ->
      if not (Navette_kit.Headers.is_name p) then
        invalid_arg
          (Printf.sprintf "Navette_ws: invalid subprotocol token %S" p);
      if Hashtbl.mem seen p then
        invalid_arg (Printf.sprintf "Navette_ws: duplicate subprotocol %S" p);
      Hashtbl.add seen p ())
    protocols

type origins = [ `Any | `Same_host | `List of string list ]

(* Whether the page that opens the WebSocket may. A browser sends its origin,
   and the user's cookies, whatever the page's site: without a check, any
   site could talk to the server as its user. Other programs send no
   [Origin], and hold no user's cookies. *)
let origin_allowed ?(https = false) ~(origins : origins) headers =
  match
    (origins, List.map trim_ows (Navette_kit.Headers.get_all headers "origin"))
  with
  | `Any, _ | _, [] -> true
  | `List allowed, [ origin ] ->
      List.mem
        (String.lowercase_ascii origin)
        (List.map String.lowercase_ascii allowed)
  | `Same_host, [ origin ] -> (
      match
        (Navette_kit.Url.parse origin, Navette_kit.Headers.get headers "host")
      with
      | Ok o, Some host -> (
          if
            (* When the server knows the connection is HTTPS (direct TLS or
             [tls_proxy]), refuse plaintext [http://] origins to prevent
             mixed-scheme CSWSH. Behind an unconfigured TLS-terminating proxy
             ([https = false]), use the origin's scheme for the default port. *)
            https && not o.https
          then false
          else
            let scheme = if https || o.https then "https://" else "http://" in
            match Navette_kit.Url.parse (scheme ^ trim_ows host) with
            | Ok h -> o.host = h.host && o.port = h.port
            | Error _ -> false)
      | _ -> false)
  | _ -> false

type server_check =
  | Accept of { key : string; accept : string; protocols : string list }
  | Reject of { status : int; headers : (string * string) list; body : string }

let check_server_request ~https ~origins ~protocol ~meth ~headers =
  if protocol <> `Http1 then
    Reject
      {
        status = 426;
        headers = [ ("Upgrade", "websocket"); ("Connection", "Upgrade") ];
        body = "HTTP/1.1 is required for WebSocket upgrade";
      }
  else if meth <> `GET then
    Reject
      {
        status = 405;
        headers = [ ("Allow", "GET") ];
        body = "Method Not Allowed";
      }
  else if
    List.exists
      (fun v -> trim_ows v <> "0")
      (Navette_kit.Headers.get_all headers "content-length")
    || Navette_kit.Headers.mem headers "transfer-encoding"
  then
    Reject
      {
        status = 400;
        headers = [];
        body = "WebSocket upgrade request must not carry a body";
      }
  else if
    (not (header_has_token headers "upgrade" "websocket"))
    || not (header_has_token headers "connection" "upgrade")
  then
    Reject
      {
        status = 426;
        headers = [ ("Upgrade", "websocket"); ("Connection", "Upgrade") ];
        body = "Upgrade Required";
      }
  else if not (origin_allowed ~https ~origins headers) then
    Reject { status = 403; headers = []; body = "Origin not allowed" }
  else
    match Navette_kit.Headers.get_all headers "sec-websocket-version" with
    | [ v ] when trim_ows v = "13" -> (
        match Navette_kit.Headers.get_all headers "sec-websocket-key" with
        | [ k ] when is_valid_key k -> (
            let key = trim_ows k in
            match
              parse_protocols
                (Navette_kit.Headers.get_all headers "sec-websocket-protocol")
            with
            | Error msg -> Reject { status = 400; headers = []; body = msg }
            | Ok protocols -> Accept { key; accept = accept_key key; protocols }
            )
        | _ ->
            Reject
              {
                status = 400;
                headers = [];
                body = "Missing or invalid Sec-WebSocket-Key";
              })
    | _ ->
        Reject
          {
            status = 426;
            headers = [ ("Sec-WebSocket-Version", "13") ];
            body = "Unsupported WebSocket version";
          }

let check_client_response ~expected_accept ~offered_protocols headers =
  if not (header_has_token headers "upgrade" "websocket") then
    Error "missing or invalid Upgrade header"
  else if not (header_has_token headers "connection" "upgrade") then
    Error "missing or invalid Connection header"
  else
    match Navette_kit.Headers.get_all headers "sec-websocket-accept" with
    | [ v ] when trim_ows v = expected_accept -> (
        let ext =
          List.exists
            (fun v -> trim_ows v <> "")
            (Navette_kit.Headers.get_all headers "sec-websocket-extensions")
        in
        if ext then Error "unexpected Sec-WebSocket-Extensions"
        else
          match
            Navette_kit.Headers.get_all headers "sec-websocket-protocol"
          with
          | [] -> Ok None
          | [ v ] ->
              let proto = trim_ows v in
              if proto = "" then Error "empty Sec-WebSocket-Protocol"
              else if not (List.mem proto offered_protocols) then
                Error
                  (Printf.sprintf "server selected unoffered protocol %S" proto)
              else Ok (Some proto)
          | _ -> Error "multiple Sec-WebSocket-Protocol headers")
    | _ -> Error "missing or invalid Sec-WebSocket-Accept"
