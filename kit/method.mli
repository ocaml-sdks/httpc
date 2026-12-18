(** A request's method. *)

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
(** [`Other] is for any other method, such as WebDAV's or CONNECT, in
    uppercase: methods are case-sensitive, and "get" is not GET. *)

val to_string : t -> string

val of_string : string -> t
(** The constructor of one of the eight methods above, written in
    uppercase, or [`Other]. *)

val is_safe : t -> bool
(** GET, HEAD, OPTIONS and TRACE, which only read (RFC 9110, section
    9.2.1). *)

val is_idempotent : t -> bool
(** The safe methods, PUT and DELETE, which have the same effect sent once
    or twice (RFC 9110, section 9.2.2): a client may send them again after
    a failure. *)
