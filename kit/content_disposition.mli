(** [Content-Disposition] headers (RFC 6266 and RFC 8187 [filename*]). *)

val filename : string -> string option
(** Extracts the filename from a [Content-Disposition] header value. Prefers
    RFC 8187 [filename*] over [filename] when both are present.

    The name is what the peer sent, decoded: it may hold [/], a backslash, [..],
    NUL, CR, LF or invalid UTF-8, such as ["../../etc/passwd"]. Do not use
    it as a path as it is: {!basename} gives a name that is safe to join
    to a directory. *)

val basename : string -> string option
(** [basename name] is the last component of [name], after its last [/]
    or backslash, if that component is safe as a file name in a directory of
    one's own: not empty, neither [.] nor [..], without a control character
    (below [0x20], or [0x7F]), and valid UTF-8. [None] otherwise. It
    does not check for names that a system reserves, such as Windows's
    [CON] or [NUL]. *)

val attachment : ?filename:string -> unit -> string
(** Builds an [attachment] [Content-Disposition] header value, adding
    [filename] (and RFC 8187 [filename*] for non-ASCII names). *)

val inline : ?filename:string -> unit -> string
(** Builds an [inline] [Content-Disposition] header value. *)
