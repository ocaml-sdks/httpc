(** Headers, as a list of names and values, in the order in which they are sent
    or received.

    These functions ignore the case of names when they compare them, as HTTP
    requires. They do not change the case, the value or the place of the headers
    that you did not ask to change. *)

type t = (string * string) list

val get : t -> string -> string option
(** The value of the first header of this name. *)

val get_all : t -> string -> string list
(** The values of all the headers of this name, in order. *)

val mem : t -> string -> bool

val set : t -> string -> string -> t
(** [set h name value] replaces the first header of this name, at the same
    place, and removes the others of this name. If there is none, it adds the
    header at the end. *)

val add : t -> string -> string -> t
(** Adds a header at the end, even if there is already one of this name. *)

val remove : t -> string -> t
(** Removes all the headers of this name. *)

val with_defaults : defaults:t -> t -> t
(** [with_defaults ~defaults h] adds to [h], at the end, the headers of
    [defaults] whose names are not in [h]. *)

val is_name : string -> bool
(** Whether a string can be the name of a header, or a method (a token, in RFC
    9110, section 5.1). *)

val is_value : string -> bool
(** Whether a string can be the value of a header (RFC 9110, section 5.5). It
    may contain visible characters, spaces, tabs, and bytes from 0x80, but no
    other control character. In particular, a line break would end the header,
    and what follows would become another header. *)
