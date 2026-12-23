(** URL query string encoding, decoding and appending.

    {!append} adds parameters after any existing query without decoding or
    re-encoding what is already there. *)

val encode : ?space_as_plus:bool -> (string * string) list -> string
(** [encode params] encodes [params] as [k1=v1&k2=v2]. A space becomes ["%20"],
    or ['+'], as in a form, if [space_as_plus] is [true] ([false] by
    default). *)

val decode : ?plus_as_space:bool -> string -> (string * string) list option
(** [decode ?plus_as_space q] parses a query string (with or without a
    leading ['?']) into key-value pairs, preserving order and duplicates.
    A key without ['='] gets value [""]. Returns [None] on invalid percent
    encoding. [plus_as_space] defaults to [true]. *)

val append : ?space_as_plus:bool -> string -> (string * string) list -> string
(** [append url params] appends encoded [params] to [url], using ['?'] or
    ['&'] as needed, without modifying the existing path or query. Any
    ['#fragment'] stays at the end. *)

val split_target : string -> string * string option
(** [split_target target] splits a request target such as ["/items?a=1"]
    into [("/items", Some "a=1")], or [("/items", None)] when there is no
    query. *)

val of_target : string -> (string * string) list
(** [of_target target] extracts and decodes query parameters from a request
    target. Returns [[]] if there is no query. A parameter whose
    percent-encoding is not valid is left out, and the others are kept: use
    {!split_target} and {!decode} to refuse such a query. *)
