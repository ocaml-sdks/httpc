(* Proxies: which one a request goes through, as libcurl 8.20 decides it
   (lib/url.c, lib/noproxy.c, lib/getenv.c), and the CONNECT exchange's
   bytes. *)

type config =
  | From_env
  | No_proxy
  | Proxy of { url : string; no_proxy : string }

type kind = Http | Https | Socks5 | Socks5h

type t = {
  kind : kind;
  host : string;
  port : int;
  authorization : string option;
  credentials : (string * string) option;
  key : string;
}

(* libcurl's port for a proxy that gives none: CURL_DEFAULT_PROXY_PORT,
   and CURL_DEFAULT_HTTPS_PROXY_PORT for an https:// one. *)
let default_port = function Https -> 443 | Http | Socks5 | Socks5h -> 1080

let scheme_name = function
  | Http -> "http"
  | Https -> "https"
  | Socks5 -> "socks5"
  | Socks5h -> "socks5h"

let base64 s =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let n = String.length s in
  let b = Buffer.create (((n + 2) / 3 * 4) + 1) in
  let byte i = if i < n then Char.code s.[i] else 0 in
  let rec go i =
    if i < n then (
      let v = (byte i lsl 16) lor (byte (i + 1) lsl 8) lor byte (i + 2) in
      Buffer.add_char b alphabet.[(v lsr 18) land 63];
      Buffer.add_char b alphabet.[(v lsr 12) land 63];
      Buffer.add_char b
        (if i + 1 < n then alphabet.[(v lsr 6) land 63] else '=');
      Buffer.add_char b (if i + 2 < n then alphabet.[v land 63] else '=');
      go (i + 3))
  in
  go 0;
  Buffer.contents b

(* %XX sequences; other bytes, a lone % included, as they are. *)
let percent_decode s =
  let n = String.length s in
  let b = Buffer.create n in
  let hex c =
    match c with
    | '0' .. '9' -> Some (Char.code c - 48)
    | 'a' .. 'f' -> Some (Char.code c - 87)
    | 'A' .. 'F' -> Some (Char.code c - 55)
    | _ -> None
  in
  let rec go i =
    if i < n then
      if s.[i] = '%' && i + 2 < n then (
        match (hex s.[i + 1], hex s.[i + 2]) with
        | Some h, Some l ->
            Buffer.add_char b (Char.chr ((h * 16) + l));
            go (i + 3)
        | _ ->
            Buffer.add_char b s.[i];
            go (i + 1))
      else (
        Buffer.add_char b s.[i];
        go (i + 1))
  in
  go 0;
  Buffer.contents b

let find s sub =
  let n = String.length s and m = String.length sub in
  let rec go i =
    if i + m > n then None
    else if String.sub s i m = sub then Some i
    else go (i + 1)
  in
  go 0

let is_scheme s =
  s <> ""
  && String.for_all
       (function
         | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '+' | '-' | '.' -> true
         | _ -> false)
       s

(* The messages say nothing of the URL itself, which may hold a
   password. *)
let of_url url =
  let scheme, rest =
    match find url "://" with
    | Some i ->
        ( String.lowercase_ascii (String.sub url 0 i),
          String.sub url (i + 3) (String.length url - i - 3) )
    | None -> ("http", url)
  in
  let kind =
    match scheme with
    | "http" -> Ok Http
    | "https" -> Ok Https
    | "socks5" -> Ok Socks5
    | "socks5h" -> Ok Socks5h
    | ("socks" | "socks4" | "socks4a") as s ->
        Error
          (Printf.sprintf
             "a %s:// proxy: httpc supports http://, https://, socks5:// and \
              socks5h:// proxies only"
             s)
    | s when is_scheme s ->
        Error
          (Printf.sprintf
             "a proxy with the scheme %s: httpc supports http://, https://, \
              socks5:// and socks5h:// proxies only"
             s)
    | _ -> Error "a proxy URL with a bad scheme"
  in
  match kind with
  | Error m -> Error m
  | Ok kind -> (
      let stop =
        match
          List.filter_map (fun c -> String.index_opt rest c) [ '/'; '?'; '#' ]
        with
        | [] -> String.length rest
        | l -> List.fold_left min max_int l
      in
      let authority = String.sub rest 0 stop in
      let userinfo, hostport =
        match String.rindex_opt authority '@' with
        | Some i ->
            ( Some (String.sub authority 0 i),
              String.sub authority (i + 1) (String.length authority - i - 1) )
        | None -> (None, authority)
      in
      let is_ipv6_literal s =
        s <> "" && String.contains s ':'
        && String.for_all
             (function
               | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' | ':' | '.' -> true
               | _ -> false)
             s
      in
      let host_port =
        if String.length hostport > 0 && hostport.[0] = '[' then
          match String.index_opt hostport ']' with
          | None -> None
          | Some j ->
              let host = String.sub hostport 1 (j - 1) in
              let rest =
                String.sub hostport (j + 1) (String.length hostport - j - 1)
              in
              if not (is_ipv6_literal host) then None
              else if rest = "" then Some (host, None)
              else if rest.[0] = ':' then
                Some (host, Some (String.sub rest 1 (String.length rest - 1)))
              else None
        else
          let host, port =
            match String.rindex_opt hostport ':' with
            | Some j ->
                ( String.sub hostport 0 j,
                  Some
                    (String.sub hostport (j + 1)
                       (String.length hostport - j - 1)) )
            | None -> (hostport, None)
          in
          if String.exists (fun c -> c = ':' || c = '[' || c = ']') host then
            None
          else Some (host, port)
      in
      match host_port with
      | None -> Error "the proxy's URL has a bad host"
      | Some (host, port) -> (
          let port =
            match port with
            | None | Some "" -> Some (default_port kind)
            | Some p when not (Syntax.is_digits p) -> None
            | Some p -> (
                match int_of_string_opt p with
                | Some p when p > 0 && p < 65536 -> Some p
                | _ -> None)
          in
          match port with
          | _ when host = "" -> Error "the proxy's URL has no host"
          | _ when not (Syntax.is_authority host) ->
              Error
                "the proxy's host has characters that a URL does not allow \
                 there"
          | None -> Error "the proxy's URL has a bad port"
          | Some port -> (
              let host = String.lowercase_ascii host in
              let credentials =
                match userinfo with
                | None | Some "" -> None
                | Some u ->
                    let user, password =
                      match String.index_opt u ':' with
                      | Some i ->
                          ( String.sub u 0 i,
                            String.sub u (i + 1) (String.length u - i - 1) )
                      | None -> (u, "")
                    in
                    Some (percent_decode user, percent_decode password)
              in
              match (kind, credentials) with
              | (Socks5 | Socks5h), Some (user, password)
                when String.length user > 255 || String.length password > 255 ->
                  (* RFC 1929: a byte gives each one's length. *)
                  Error
                    "the SOCKS5 proxy's user or password is longer than 255 \
                     bytes"
              | (Socks5 | Socks5h), Some ("", _) ->
                  Error "the SOCKS5 proxy's URL has a password but no user"
              | _ ->
                  let authorization =
                    match (kind, credentials) with
                    | (Http | Https), Some (user, password) ->
                        Some ("Basic " ^ base64 (user ^ ":" ^ password))
                    | _ -> None
                  in
                  let credentials =
                    match kind with
                    | Socks5 | Socks5h -> credentials
                    | Http | Https -> None
                  in
                  Ok
                    {
                      kind;
                      host;
                      port;
                      authorization;
                      credentials;
                      key =
                        String.concat "/"
                          ([ scheme_name kind; host; string_of_int port ]
                          @
                          match (authorization, credentials) with
                          | Some a, _ -> [ a ]
                          | None, Some (u, p) -> [ base64 u ^ ":" ^ base64 p ]
                          | None, None -> [ "" ]);
                    })))

(* noproxy.c *)

let is_blank c = c = ' ' || c = '\t'

(* A host name against a pattern: the name itself, or a domain that
   contains it. A dot at either end of the pattern does not count. *)
let match_host token name =
  let token =
    let n = String.length token in
    if n > 0 && token.[n - 1] = '.' then String.sub token 0 (n - 1) else token
  in
  let token =
    let n = String.length token in
    if n > 0 && token.[0] = '.' then String.sub token 1 (n - 1) else token
  in
  let t = String.length token and n = String.length name in
  if t = 0 then false
  else if t = n then String.lowercase_ascii token = String.lowercase_ascii name
  else if t < n then
    name.[n - t - 1] = '.'
    && String.lowercase_ascii token
       = String.lowercase_ascii (String.sub name (n - t) t)
  else false

(* An address against a pattern: an address, with [/bits] or not. *)
let match_ip ~v6 token name =
  let address, bits =
    match String.index_opt token '/' with
    | None -> (token, Some 0)
    | Some i ->
        let b = String.sub token (i + 1) (String.length token - i - 1) in
        ( String.sub token 0 i,
          if Syntax.is_digits b then
            match int_of_string_opt b with
            | Some v when v <= 128 -> Some v
            | _ -> None
          else None )
  in
  match bits with
  | None -> false
  | Some bits -> (
      if v6 then
        (* No bits: all 128. *)
        let bits = if bits = 0 then 128 else bits in
        match (Ipaddr.V6.of_string name, Ipaddr.V6.of_string address) with
        | Ok a, Ok b when bits <= 128 ->
            Ipaddr.V6.Prefix.mem a (Ipaddr.V6.Prefix.make bits b)
        | _ -> false
      else
        (* No bits, or 32, or 0: the address itself. *)
        match (Ipaddr.V4.of_string name, Ipaddr.V4.of_string address) with
        | Ok a, Ok b when bits <= 32 ->
            if bits = 0 || bits = 32 then Ipaddr.V4.compare a b = 0
            else Ipaddr.V4.Prefix.mem a (Ipaddr.V4.Prefix.make bits b)
        | _ -> false)

let no_proxy list ~host =
  if host = "" || list = "" then false
  else if list = "*" then true
  else
    let kind =
      match Ipaddr.V4.of_string host with
      | Ok _ -> `V4
      | Error _ -> (
          match Ipaddr.V6.of_string host with Ok _ -> `V6 | Error _ -> `Host)
    in
    let name =
      let n = String.length host in
      if kind = `Host && host.[n - 1] = '.' then String.sub host 0 (n - 1)
      else host
    in
    let n = String.length list in
    let rec skip_blanks i =
      if i < n && is_blank list.[i] then skip_blanks (i + 1) else i
    in
    let rec go i =
      let i = skip_blanks i in
      if i >= n then false
      else
        let rec token_end j =
          if j < n && (not (is_blank list.[j])) && list.[j] <> ',' then
            token_end (j + 1)
          else j
        in
        let j = token_end i in
        let token = String.sub list i (j - i) in
        let matched =
          token <> ""
          &&
          match kind with
          | `Host -> match_host token name
          | `V4 -> match_ip ~v6:false token name
          | `V6 -> match_ip ~v6:true token name
        in
        if matched then true
        else
          (* A blank not followed by a comma ends the list. *)
          let j = skip_blanks j in
          if j < n && list.[j] = ',' then
            let rec commas k =
              if k < n && list.[k] = ',' then commas (k + 1) else k
            in
            go (commas j)
          else false
    in
    go 0

(* url.c: an empty variable is no variable (getenv.c); the lowercase name
   first, but for HTTP_PROXY, which is not read at all: a CGI program's
   environment has HTTP_PROXY from a request's Proxy header
   ("httpoxy"). *)
let getenv_first getenv names =
  List.find_map
    (fun n -> match getenv n with Some "" | None -> None | v -> v)
    names

let env_proxy ~getenv ~https =
  getenv_first getenv
    (if https then [ "https_proxy"; "HTTPS_PROXY"; "all_proxy"; "ALL_PROXY" ]
     else [ "http_proxy"; "all_proxy"; "ALL_PROXY" ])

let env_no_proxy ~getenv = getenv_first getenv [ "no_proxy"; "NO_PROXY" ]

let resolve ?(getenv = Sys.getenv_opt) config =
  match config with
  | No_proxy -> fun ~https:_ ~host:_ -> Ok None
  | Proxy { url; no_proxy = list } ->
      let proxy = of_url url in
      fun ~https:_ ~host ->
        if no_proxy list ~host then Ok None else Result.map Option.some proxy
  | From_env -> (
      let list = Option.value (env_no_proxy ~getenv) ~default:"" in
      let parse = Option.map of_url in
      let http = parse (env_proxy ~getenv ~https:false)
      and https = parse (env_proxy ~getenv ~https:true) in
      fun ~https:s ~host ->
        if no_proxy list ~host then Ok None
        else
          match if s then https else http with
          | None -> Ok None
          | Some p -> Result.map Option.some p)

(* The CONNECT exchange *)

let authority ~host ~port =
  let n = String.length host in
  if n >= 2 && host.[0] = '[' && host.[n - 1] = ']' then
    Printf.sprintf "%s:%d" host port
  else if String.contains host ':' then Printf.sprintf "[%s]:%d" host port
  else Printf.sprintf "%s:%d" host port

let connect_request p ~host ~port =
  if host = "" || String.exists (fun c -> c <= ' ' || c = '\127') host then
    invalid_arg "Httpc.Proxy.connect_request: invalid host";
  let a = authority ~host ~port in
  String.concat ""
    ([ "CONNECT "; a; " HTTP/1.1\r\nHost: "; a; "\r\n" ]
    @ (match p.authorization with
      | Some v -> [ "Proxy-Authorization: "; v; "\r\n" ]
      | None -> [])
    @ [ "\r\n" ])

type reader = {
  buf : Buffer.t;
  mutable start : int; (* of the answer: after the interim ones *)
  mutable scanned : int;
}

let reader () = { buf = Buffer.create 256; start = 0; scanned = 0 }

(* As Connection's limit on a response's head. *)
let max_head = 256 * 1024

(* The status of a status line, "HTTP/1.x DDD" then a space or the line's
   end. *)
let status line =
  let n = String.length line in
  if
    n >= 12
    && String.sub line 0 7 = "HTTP/1."
    && line.[7] >= '0'
    && line.[7] <= '9'
    && line.[8] = ' '
    && (n = 12 || line.[12] = ' ' || (n = 13 && line.[12] = '\r'))
  then
    match (line.[9], line.[10], line.[11]) with
    | ('1' .. '9' as a), ('0' .. '9' as b), ('0' .. '9' as c) ->
        Some
          (((Char.code a - 48) * 100)
          + ((Char.code b - 48) * 10)
          + Char.code c - 48)
    | _ -> None
  else None

(* The head ends with an empty line: lines end with LF, with a CR before it
   or not, as libcurl reads them. *)
let rec feed r s =
  Buffer.add_string r.buf s;
  let b = r.buf in
  let n = Buffer.length b in
  let at i = Buffer.nth b i in
  let rec find i =
    if i >= n then None
    else if at i = '\n' then
      if i + 1 < n && at (i + 1) = '\n' then Some (i + 2)
      else if i + 2 < n && at (i + 1) = '\r' && at (i + 2) = '\n' then
        Some (i + 3)
      else find (i + 1)
    else find (i + 1)
  in
  let too_large () =
    `Malformed
      (Printf.sprintf "an answer to CONNECT larger than %d KiB" (max_head / 1024))
  in
  match find (max r.start (r.scanned - 2)) with
  | None ->
      r.scanned <- n;
      if n > max_head then too_large () else `More
  | Some e when e > max_head -> too_large ()
  | Some e -> (
      let rec line_end i =
        if i < n && at i <> '\n' then line_end (i + 1) else i
      in
      let line = Buffer.sub b r.start (line_end r.start - r.start) in
      match status line with
      | Some s when s >= 100 && s < 200 && s <> 101 ->
          (* An interim answer: the next one follows. *)
          r.start <- e;
          r.scanned <- e;
          feed r ""
      | None -> `Malformed "the answer to CONNECT is not HTTP/1"
      | Some s when s >= 200 && s < 300 -> `Established (Buffer.sub b e (n - e))
      | Some s -> `Refused s)

(* SOCKS5 (RFC 1928), with a user and a password (RFC 1929) *)

type socks_phase = Method | Auth | Reply | Done

type socks = {
  credentials : (string * string) option;
  request : string; (* the CONNECT request, sent once a method is chosen *)
  input : Buffer.t; (* the bytes of the current phase's answer *)
  mutable phase : socks_phase;
}

let byte n = String.make 1 (Char.chr n)
let port_bytes port = byte (port lsr 8) ^ byte (port land 0xFF)

let socks_address ?address host =
  let ip a =
    match a with
    | Ipaddr.V4 v4 -> Ok (byte 1 ^ Ipaddr.V4.to_octets v4)
    | Ipaddr.V6 v6 -> Ok (byte 4 ^ Ipaddr.V6.to_octets v6)
  in
  match address with
  | Some a -> ip a
  | None -> (
      match Ipaddr.of_string host with
      | Ok a -> ip a
      | Error _ ->
          let n = String.length host in
          if n = 0 then Error "SOCKS5: an empty host name"
          else if n > 255 then
            Error
              "SOCKS5: the host's name is longer than 255 bytes, which the \
               proxy cannot be given"
          else Ok (byte 3 ^ byte n ^ host))

let socks_start (p : t) ?address ~host ~port () =
  if port < 0 || port > 65535 then Error "SOCKS5: bad port"
  else
    match socks_address ?address host with
    | Error m -> Error m
    | Ok address ->
        let greeting =
          (* VER, NMETHODS, METHODS: none, and a user and a password if the
           URL gives them. *)
          match p.credentials with
          | None -> "\005\001\000"
          | Some _ -> "\005\002\000\002"
        in
        Ok
          ( {
              credentials = p.credentials;
              (* VER, CMD (CONNECT), RSV, ATYP and DST.ADDR, DST.PORT *)
              request = "\005\001\000" ^ address ^ port_bytes port;
              input = Buffer.create 32;
              phase = Method;
            },
            greeting )

let socks_auth (user, password) =
  String.concat ""
    [
      byte 1;
      byte (String.length user);
      user;
      byte (String.length password);
      password;
    ]

let socks_reply = function
  | 1 -> "general SOCKS server failure"
  | 2 -> "connection not allowed by ruleset"
  | 3 -> "network unreachable"
  | 4 -> "host unreachable"
  | 5 -> "connection refused"
  | 6 -> "TTL expired"
  | 7 -> "command not supported"
  | 8 -> "address type not supported"
  | _ -> "unassigned reply"

let bytes_after = "SOCKS5: bytes after the proxy's answer, before the client's"

(* Each phase's answer is decided as soon as its bytes allow: a failure,
   from its first bytes; a success, once whole. No byte may follow it, as
   the proxy must wait for the client, but after the last answer: they come
   from the host. *)
let socks_feed s data =
  Buffer.add_string s.input data;
  let b = s.input in
  let n = Buffer.length b in
  let at i = Char.code (Buffer.nth b i) in
  let next phase send =
    if n > 2 then `Failed bytes_after
    else (
      Buffer.clear b;
      s.phase <- phase;
      `Send send)
  in
  match s.phase with
  | Done ->
      Buffer.clear b;
      `Established data
  | Method -> (
      if n >= 1 && at 0 <> 5 then
        `Failed "SOCKS5: the proxy's answer is not SOCKS5"
      else if n < 2 then `More
      else
        match (at 1, s.credentials) with
        | 0, _ -> next Reply s.request
        | 2, Some c -> next Auth (socks_auth c)
        | 2, None ->
            `Failed
              "SOCKS5: the proxy wants a user and a password, which its URL \
               does not give"
        | 0xFF, None ->
            `Failed
              "SOCKS5: the proxy wants authentication, and its URL gives no \
               user and password"
        | 0xFF, Some _ ->
            `Failed
              "SOCKS5: the proxy accepts neither no authentication nor a user \
               and password"
        | m, _ ->
            `Failed
              (Printf.sprintf
                 "SOCKS5: the proxy chose an authentication method that was \
                  not offered (%d)"
                 m))
  | Auth ->
      (* The version, 1, is not checked, as with libcurl: some servers
         answer 5. *)
      if n < 2 then `More
      else if at 1 <> 0 then
        `Failed
          (Printf.sprintf
             "SOCKS5: the proxy refused the user and password (status %d)"
             (at 1))
      else next Reply s.request
  | Reply -> (
      if n >= 1 && at 0 <> 5 then
        `Failed "SOCKS5: the proxy's reply is not SOCKS5"
      else if n < 2 then `More
      else if at 1 <> 0 then
        `Failed
          (Printf.sprintf "SOCKS5: the proxy could not connect: %s (%d)"
             (socks_reply (at 1))
             (at 1))
      else if n < 4 then `More
      else
        let length =
          match at 3 with
          | 1 -> Some 10
          | 4 -> Some 22
          | 3 -> if n >= 5 then Some (7 + at 4) else Some max_int
          | _ -> None
        in
        match length with
        | None -> `Failed "SOCKS5: an address of unknown type in the reply"
        | Some l when n < l -> `More
        | Some l ->
            let rest = Buffer.sub b l (n - l) in
            Buffer.clear b;
            s.phase <- Done;
            `Established rest)
