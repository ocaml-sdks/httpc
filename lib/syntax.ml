(* What HTTP allows in a method, a header and a URL (RFC 9110, RFC 3986).
   A byte that a request may not carry could end a line of the request,
   and so add lines of the caller's choosing to it; a byte that a response
   may not carry reaches the caller, who may copy it on. *)

open Navette_kit

(* A method or a header's name. *)
let is_token = Headers.is_name
let is_field_value = Headers.is_value

let is_digits s =
  s <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) s

(* [n] is [lower], in any case. [lower] is in lower case. *)
let equal_lower n lower =
  let len = String.length n in
  len = String.length lower
  &&
  let rec from i =
    i = len || (Char.lowercase_ascii n.[i] = lower.[i] && from (i + 1))
  in
  from 0

(* The first header that breaks these rules, as a message, if any. Names
   that start with ':' are HTTP/2's pseudo-headers, which h2 checks. *)
let bad_header headers =
  List.find_map
    (fun (n, v) ->
      if String.length n > 0 && n.[0] = ':' then None
      else if not (is_token n) then Some (Printf.sprintf "a header name %S" n)
      else if not (is_field_value v) then
        Some (Printf.sprintf "a control character in the value of %s" n)
      else if equal_lower n "content-length" && not (is_digits v) then
        Some (Printf.sprintf "a Content-Length of %S" v)
      else None)
    headers

let is_authority = Url.is_authority
