(* Proxies: which one a request goes through, as libcurl 8.20 decides it
   (lib/url.c, lib/noproxy.c, lib/getenv.c), and the CONNECT exchange's
   bytes. *)

type config =
  | From_env
  | No_proxy
  | Proxy of { url : string; no_proxy : string }

type t = {
  host : string;
  port : int;
  authorization : string option;
  key : string;
}

(* libcurl's port for a proxy that gives none (CURL_DEFAULT_PROXY_PORT). *)
let default_port = 1080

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
  match scheme with
  | "http" -> (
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
      let host, port =
        if String.length hostport > 0 && hostport.[0] = '[' then
          match String.index_opt hostport ']' with
          | None -> ("", None)
          | Some j ->
              let rest =
                String.sub hostport (j + 1) (String.length hostport - j - 1)
              in
              ( String.sub hostport 1 (j - 1),
                if rest = "" then None
                else if rest.[0] = ':' then
                  Some (String.sub rest 1 (String.length rest - 1))
                else Some rest )
        else
          match String.rindex_opt hostport ':' with
          | Some j ->
              ( String.sub hostport 0 j,
                Some
                  (String.sub hostport (j + 1) (String.length hostport - j - 1))
              )
          | None -> (hostport, None)
      in
      let port =
        match port with
        | None | Some "" -> Some default_port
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
            "the proxy's host has characters that a URL does not allow there"
      | None -> Error "the proxy's URL has a bad port"
      | Some port ->
          let host = String.lowercase_ascii host in
          let authorization =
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
                Some
                  ("Basic "
                  ^ base64 (percent_decode user ^ ":" ^ percent_decode password)
                  )
          in
          Ok
            {
              host;
              port;
              authorization;
              key =
                Printf.sprintf "%s/%d/%s" host port
                  (Option.value authorization ~default:"");
            })
  | "https" -> Error "an https:// proxy: httpc supports http:// proxies only"
  | ("socks" | "socks4" | "socks4a" | "socks5" | "socks5h") as s ->
      Error
        (Printf.sprintf "a %s:// proxy: httpc supports http:// proxies only" s)
  | s when is_scheme s ->
      Error
        (Printf.sprintf
           "a proxy with the scheme %s: httpc supports http:// proxies only" s)
  | _ -> Error "a proxy URL with a bad scheme"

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
  if t = n then String.lowercase_ascii token = String.lowercase_ascii name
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
  if String.contains host ':' then Printf.sprintf "[%s]:%d" host port
  else Printf.sprintf "%s:%d" host port

let connect_request p ~host ~port =
  let a = authority ~host ~port in
  String.concat ""
    ([ "CONNECT "; a; " HTTP/1.1\r\nHost: "; a; "\r\n" ]
    @ (match p.authorization with
      | Some v -> [ "Proxy-Authorization: "; v; "\r\n" ]
      | None -> [])
    @ [ "\r\n" ])

type reader = { buf : Buffer.t; mutable scanned : int }

let reader () = { buf = Buffer.create 256; scanned = 0 }

(* As Connection's limit on a response's head. *)
let max_head = 256 * 1024

(* The status of a status line, "HTTP/1.x DDD" then a space or the line's
   end. *)
let status line =
  let n = String.length line in
  if
    n >= 12
    && String.sub line 0 7 = "HTTP/1."
    && line.[8] = ' '
    && (n = 12 || line.[12] = ' ' || line.[12] = '\r')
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
let feed r s =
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
  match find (max 0 (r.scanned - 2)) with
  | None ->
      r.scanned <- n;
      if n > max_head then too_large () else `More
  | Some e when e > max_head -> too_large ()
  | Some e -> (
      let rec line_end i =
        if i < n && at i <> '\n' then line_end (i + 1) else i
      in
      match status (Buffer.sub b 0 (line_end 0)) with
      | None -> `Malformed "the answer to CONNECT is not HTTP/1"
      | Some s when s >= 200 && s < 300 ->
          if e < n then
            `Malformed "bytes after the answer to CONNECT, before TLS"
          else `Established
      | Some s -> `Refused s)
