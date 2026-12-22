(* A URL's host and port: the characters of RFC 3986's authority, in
   ASCII. *)
let is_authority s =
  s <> ""
  && String.for_all
       (function
         | 'a' .. 'z'
         | 'A' .. 'Z'
         | '0' .. '9'
         | '-' | '.' | '_' | '~' | '!' | '$' | '&' | '\'' | '(' | ')' | '*'
         | '+' | ',' | ';' | '=' | '%' | ':' | '[' | ']' ->
             true
         | _ -> false)
       s

let is_ipv6_literal s =
  s <> "" && String.contains s ':'
  && String.for_all
       (function
         | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' | ':' | '.' -> true | _ -> false)
       s

let is_target s = String.for_all (fun c -> c > ' ' && c <> '\127') s

let is_digits s =
  s <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) s

type t = {
  https : bool;
  host : string; (* without the brackets of an IPv6 address *)
  port : int;
  target : string; (* the path and the query, "/" at least *)
  authority : string; (* for the Host header *)
}

let parse url =
  let scheme, rest =
    match String.index_opt url ':' with
    | Some i when i + 2 < String.length url && String.sub url i 3 = "://" ->
        ( String.lowercase_ascii (String.sub url 0 i),
          String.sub url (i + 3) (String.length url - i - 3) )
    | _ -> ("", url)
  in
  match scheme with
  | "http" | "https" -> (
      let https = scheme = "https" in
      let n = String.length rest in
      let stop =
        let rec go i =
          if i >= n then n
          else match rest.[i] with '/' | '?' | '#' -> i | _ -> go (i + 1)
        in
        go 0
      in
      let authority = String.sub rest 0 stop in
      let target =
        let t = String.sub rest stop (n - stop) in
        let t =
          match String.index_opt t '#' with
          | Some i -> String.sub t 0 i
          | None -> t
        in
        if t = "" then "/" else if t.[0] = '?' then "/" ^ t else t
      in
      let authority_host =
        (* user:password@ is not supported: credentials go in headers. *)
        if String.contains authority '@' then None else Some authority
      in
      match authority_host with
      | None -> Error "credentials in the URL are not supported"
      | Some a when not (is_authority a) ->
          Error
            "the URL's host has characters that a URL does not allow there: a \
             host in another script goes in its ASCII form (punycode)"
      | Some _ when not (is_target target) ->
          Error
            "the URL's path or query has spaces or control characters: they go \
             percent-encoded"
      | Some a -> (
          (* An IPv6 address in brackets, then the port, if any; or a name
             or an IPv4 address, without a colon or a bracket. [None] for
             anything else. *)
          let host_port =
            if String.length a > 0 && a.[0] = '[' then
              match String.index_opt a ']' with
              | None -> None
              | Some j ->
                  let host = String.sub a 1 (j - 1) in
                  let rest = String.sub a (j + 1) (String.length a - j - 1) in
                  if not (is_ipv6_literal host) then None
                  else if rest = "" then Some (host, None)
                  else if rest.[0] = ':' then
                    Some
                      (host, Some (String.sub rest 1 (String.length rest - 1)))
                  else None
            else
              let host, port =
                match String.rindex_opt a ':' with
                | Some j ->
                    ( String.sub a 0 j,
                      Some (String.sub a (j + 1) (String.length a - j - 1)) )
                | None -> (a, None)
              in
              if String.exists (fun c -> c = ':' || c = '[' || c = ']') host
              then None
              else Some (host, port)
          in
          match host_port with
          | None -> Error "bad host in the URL"
          | Some (host, port) -> (
              let default = if https then 443 else 80 in
              let port =
                match port with
                | None | Some "" -> Some default
                | Some p when not (is_digits p) -> None
                | Some p -> (
                    match int_of_string_opt p with
                    | Some p when p > 0 && p < 65536 -> Some p
                    | _ -> None)
              in
              match port with
              | _ when host = "" -> Error "no host in the URL"
              | None -> Error "bad port in the URL"
              | Some port ->
                  let authority =
                    let n = String.length a in
                    if n > 0 && a.[n - 1] = ':' then String.sub a 0 (n - 1)
                    else a
                  in
                  Ok
                    {
                      https;
                      host = String.lowercase_ascii host;
                      port;
                      target;
                      authority;
                    })))
  (* Not the URL, whose query may hold a secret: its scheme, if it looks
     like one. *)
  | _ ->
      let is_scheme =
        scheme <> ""
        && String.for_all
             (function
               | 'a' .. 'z' | '0' .. '9' | '+' | '-' | '.' -> true | _ -> false)
             scheme
      in
      Error
        (if is_scheme then "not an http or https URL: " ^ scheme ^ "://"
         else "not an http or https URL")

let origin url =
  match parse url with
  | Ok u -> Some ((if u.https then "https" else "http"), u.host, u.port)
  | Error _ -> None

let same_origin a b =
  match (origin a, origin b) with Some o1, Some o2 -> o1 = o2 | _ -> false

(* RFC 3986 §5.2.4 remove_dot_segments. *)
let remove_dot_segments path =
  let len = String.length path in
  let out = ref [] in
  let starts_with i prefix =
    let plen = String.length prefix in
    i + plen <= len && String.sub path i plen = prefix
  in
  let rec loop i =
    if i >= len then ()
    else if starts_with i "../" then loop (i + 3)
    else if starts_with i "./" then loop (i + 2)
    else if starts_with i "/./" then loop (i + 2)
    else if i + 2 = len && starts_with i "/." then out := "/" :: !out
    else if starts_with i "/../" then (
      (match !out with _ :: rest -> out := rest | [] -> ());
      loop (i + 3))
    else if i + 3 = len && starts_with i "/.." then (
      (match !out with _ :: rest -> out := rest | [] -> ());
      out := "/" :: !out)
    else if
      (i + 1 = len && path.[i] = '.') || (i + 2 = len && starts_with i "..")
    then ()
    else
      let start = i in
      let j =
        let k = if path.[i] = '/' then i + 1 else i in
        match String.index_from_opt path k '/' with Some s -> s | None -> len
      in
      out := String.sub path start (j - start) :: !out;
      loop j
  in
  loop 0;
  let res = String.concat "" (List.rev !out) in
  if res = "" then "/" else res

let split_target_path_query target =
  match String.index_opt target '?' with
  | Some i ->
      ( String.sub target 0 i,
        Some (String.sub target (i + 1) (String.length target - i - 1)) )
  | None -> (target, None)

let has_scheme_prefix s =
  let n = String.length s in
  if n = 0 then false
  else
    match s.[0] with
    | 'a' .. 'z' | 'A' .. 'Z' ->
        let rec go i =
          if i >= n then false
          else
            match s.[i] with
            | ':' -> true
            | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '+' | '-' | '.' ->
                go (i + 1)
            | _ -> false
        in
        go 1
    | _ -> false

let normalize_url_dots url frag =
  match parse url with
  | Error _ -> None
  | Ok u ->
      let path, query = split_target_path_query u.target in
      let path = remove_dot_segments path in
      let q = match query with Some q -> "?" ^ q | None -> "" in
      let scheme_str = if u.https then "https" else "http" in
      Some (scheme_str ^ "://" ^ u.authority ^ path ^ q ^ frag)

let resolve ~base ref_str =
  match parse base with
  | Error _ -> None
  | Ok b -> (
      let ref_no_frag, ref_frag =
        match String.index_opt ref_str '#' with
        | Some i ->
            ( String.sub ref_str 0 i,
              Some (String.sub ref_str i (String.length ref_str - i)) )
        | None -> (ref_str, None)
      in
      let frag = Option.value ref_frag ~default:"" in
      if frag <> "" && not (is_target frag) then None
      else
        let scheme_str = if b.https then "https" else "http" in
        if has_scheme_prefix ref_no_frag then
          (* Absolute URI reference *)
          normalize_url_dots ref_no_frag frag
        else if
          String.length ref_no_frag >= 2
          && ref_no_frag.[0] = '/'
          && ref_no_frag.[1] = '/'
        then
          (* Scheme-relative reference: //authority/path *)
          normalize_url_dots (scheme_str ^ ":" ^ ref_no_frag) frag
        else
          let base_path, base_query = split_target_path_query b.target in
          let r_path, r_query = split_target_path_query ref_no_frag in
          let path, query =
            if r_path = "" then
              (base_path, if r_query <> None then r_query else base_query)
            else
              let merged =
                if r_path.[0] = '/' then r_path
                else
                  match String.rindex_opt base_path '/' with
                  | Some i -> String.sub base_path 0 (i + 1) ^ r_path
                  | None -> "/" ^ r_path
              in
              (remove_dot_segments merged, r_query)
          in
          let q = match query with Some q -> "?" ^ q | None -> "" in
          let resolved = scheme_str ^ "://" ^ b.authority ^ path ^ q ^ frag in
          match parse resolved with Ok _ -> Some resolved | Error _ -> None)

let secret_params =
  [
    "key";
    "api_key";
    "apikey";
    "access_token";
    "token";
    "upload_id";
    "signature";
    "sig";
    "x-amz-signature";
    "x-amz-credential";
    "x-amz-security-token";
    "x-goog-signature";
    "x-goog-credential";
    "client_secret";
    "password";
    "secret";
    "api-key";
    "auth";
    "jwt";
    "code";
    "refresh_token";
    "id_token";
  ]

(* The userinfo of the authority, between "://", or "//" in a reference
   without a scheme, and the last '@' before the path, the query or the
   fragment. *)
let redact_userinfo url =
  let authority =
    if String.starts_with ~prefix:"//" url then Some 2
    else
      match String.index_opt url ':' with
      | Some i when i + 2 < String.length url && String.sub url i 3 = "://" ->
          Some (i + 3)
      | _ -> None
  in
  match authority with
  | Some start -> (
      let n = String.length url in
      let rec stop k =
        if k >= n || url.[k] = '/' || url.[k] = '?' || url.[k] = '#' then k
        else stop (k + 1)
      in
      match String.rindex_from_opt url (stop start - 1) '@' with
      | Some a when a >= start ->
          String.sub url 0 start ^ "REDACTED" ^ String.sub url a (n - a)
      | _ -> url)
  | None -> url

let redact ?(params = secret_params) url =
  let url = redact_userinfo url in
  (* The fragment, which is not part of the last parameter's value. *)
  let url, fragment =
    match String.index_opt url '#' with
    | Some h -> (String.sub url 0 h, String.sub url h (String.length url - h))
    | None -> (url, "")
  in
  let params = List.map String.lowercase_ascii params in
  let decode s = Option.value (Pct.decode ~plus_as_space:true s) ~default:s in
  (* Parameters separated by '&' or ';', each separator kept. *)
  let pairs s =
    let b = Buffer.create (String.length s) and start = ref 0 in
    let param p =
      match String.index_opt p '=' with
      | Some e
        when List.mem
               (String.lowercase_ascii (decode (String.sub p 0 e)))
               params ->
          String.sub p 0 e ^ "=REDACTED"
      | _ -> p
    in
    String.iteri
      (fun i c ->
        if c = '&' || c = ';' then (
          Buffer.add_string b (param (String.sub s !start (i - !start)));
          Buffer.add_char b c;
          start := i + 1))
      s;
    Buffer.add_string b (param (String.sub s !start (String.length s - !start)));
    Buffer.contents b
  in
  (* A fragment may hold parameters too: OAuth's implicit flow gives its
     access token there. *)
  let fragment =
    if fragment = "" then ""
    else "#" ^ pairs (String.sub fragment 1 (String.length fragment - 1))
  in
  match String.index_opt url '?' with
  | None -> url ^ fragment
  | Some q ->
      String.sub url 0 (q + 1)
      ^ pairs (String.sub url (q + 1) (String.length url - q - 1))
      ^ fragment
