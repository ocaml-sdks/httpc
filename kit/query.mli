(** URL query string encoding, decoding and appending.

    {!append} adds parameters after any existing query without decoding or
    re-encoding what is already there. *)

val encode : ?space:[ `Plus | `Pct ] -> (string * string) list -> string
(** [encode ?space params] encodes [params] as [k1=v1&k2=v2]. [space]
    defaults to [`Pct] (["%20"]); [`Plus] encodes spaces as ['+'] (form
    style). *)

val decode : ?plus_as_space:bool -> string -> (string * string) list option
(** [decode ?plus_as_space q] parses a query string (with or without a
    leading ['?']) into key-value pairs, preserving order and duplicates.
    A key without ['='] gets value [""]. Returns [None] on invalid percent
    encoding. [plus_as_space] defaults to [true]. *)

val append :
  ?space:[ `Plus | `Pct ] -> string -> (string * string) list -> string
(** [append url params] appends encoded [params] to [url], using ['?'] or
    ['&'] as needed, without modifying the existing path or query. Any
    ['#fragment'] stays at the end. *)

val split_target : string -> string * string option
(** [split_target target] splits a request target such as ["/items?a=1"]
    into [("/items", Some "a=1")], or [("/items", None)] when there is no
    query. *)

val of_target : string -> (string * string) list
(** [of_target target] extracts and decodes query parameters from a request
    target, returning [[]] if there is no query or if it has invalid
    percent-encoding. *)
