(** HTTP [Link] headers (RFC 8288), commonly used for API pagination. *)

type t = {
  target : string;  (** The URI reference inside [<...>]. *)
  rel : string list;
      (** Lowercase relation types from the [rel] parameter (space-separated). *)
  params : (string * string) list;
      (** All parameters with lowercase names and unquoted values. *)
}

val parse : string -> t list
(** Parses a [Link] header value into its entries. Malformed entries are
    skipped. *)

val find : rel:string -> t list -> string option
(** [find ~rel links] returns the target of the first link whose [rel] list
    contains [rel] (compared case-insensitively). *)

val to_string : t list -> string
(** Formats links into a [Link] header value. *)
