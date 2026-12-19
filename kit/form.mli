(** [application/x-www-form-urlencoded] bodies. *)

val content_type : string
(** ["application/x-www-form-urlencoded"] *)

val encode : (string * string) list -> string
(** Encodes form fields using [application/x-www-form-urlencoded] rules
    (spaces encoded as ['+']). *)

val decode : string -> (string * string) list option
(** Decodes an [application/x-www-form-urlencoded] body (['+'] decoded to
    [' ']). Returns [None] on invalid percent-encoding. *)
