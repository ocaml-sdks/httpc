type t =
  [ `GET
  | `HEAD
  | `POST
  | `PUT
  | `DELETE
  | `PATCH
  | `OPTIONS
  | `TRACE
  | `Other of string ]

let to_string : t -> string = function
  | `GET -> "GET"
  | `HEAD -> "HEAD"
  | `POST -> "POST"
  | `PUT -> "PUT"
  | `DELETE -> "DELETE"
  | `PATCH -> "PATCH"
  | `OPTIONS -> "OPTIONS"
  | `TRACE -> "TRACE"
  | `Other s -> s

let of_string : string -> t = function
  | "GET" -> `GET
  | "HEAD" -> `HEAD
  | "POST" -> `POST
  | "PUT" -> `PUT
  | "DELETE" -> `DELETE
  | "PATCH" -> `PATCH
  | "OPTIONS" -> `OPTIONS
  | "TRACE" -> `TRACE
  | s -> `Other s

(* By the name, so that [`Other "GET"] is GET. *)
let is_safe m =
  match to_string m with
  | "GET" | "HEAD" | "OPTIONS" | "TRACE" -> true
  | _ -> false

let is_idempotent m =
  is_safe m || match to_string m with "PUT" | "DELETE" -> true | _ -> false
