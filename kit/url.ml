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
