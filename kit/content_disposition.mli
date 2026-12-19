(** [Content-Disposition] headers (RFC 6266 and RFC 8187 [filename*]). *)

val filename : string -> string option
(** Extracts the filename from a [Content-Disposition] header value. Prefers
    RFC 8187 [filename*] over [filename] when both are present. *)

val attachment : ?filename:string -> unit -> string
(** Builds an [attachment] [Content-Disposition] header value, adding
    [filename] (and RFC 8187 [filename*] for non-ASCII names). *)

val inline : ?filename:string -> unit -> string
(** Builds an [inline] [Content-Disposition] header value. *)
