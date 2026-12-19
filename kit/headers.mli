(** Headers, as a list of names and values, in the order they go or came.

    Names are compared in any case, as HTTP wants, but kept as they are
    given: a function changes the headers it is asked to change, and leaves
    the others where they are, in their case. *)

type t = (string * string) list

val get : t -> string -> string option
(** The value of the first header of this name. *)

val get_all : t -> string -> string list
(** The values of all the headers of this name, in order. *)

val mem : t -> string -> bool

val set : t -> string -> string -> t
(** [set h name value]: the first header of this name takes this name and
    value, in its place, and the others of this name go; without one, the
    header goes last. *)

val add : t -> string -> string -> t
(** A header after the others, whether or not one of this name is there. *)

val remove : t -> string -> t
(** Without the headers of this name. *)

val with_defaults : defaults:t -> t -> t
(** [with_defaults ~defaults h] appends any header from [defaults] whose
    name is not already present in [h] (comparing names case-insensitively),
    keeping [h] in its original order and case. *)

val is_name : string -> bool
(** A token (RFC 9110, section 5.1): what a header's name, or a method, may
    be. *)

val is_value : string -> bool
(** What a header's value may hold (RFC 9110, section 5.5): visible
    characters, spaces, tabs, and bytes from 0x80, but no other control
    character. A CR or a LF would end the header's line, and so add lines of
    someone else's choosing to the message. *)
