(** HTTP media types (RFC 9110 §8.3.1), as carried by [Content-Type]. *)

type t = {
  typ : string;  (** Lowercase primary type, e.g. ["application"]. *)
  subtype : string;  (** Lowercase subtype, e.g. ["json"]. *)
  params : (string * string) list;
      (** Parameters with lowercase names and unquoted values. *)
}

val parse : string -> t option
(** Parses a [Content-Type] header value. Returns [None] if the type or
    subtype is missing or not a valid token. *)

val charset : t -> string option
(** The [charset] parameter value, if present. *)

val is_json : t -> bool
(** [true] for [application/json] and any [*/*+json] structured suffix. *)

val to_string : t -> string
(** Formats a media type back into a [Content-Type] header value, quoting
    parameter values that contain non-token characters. *)
