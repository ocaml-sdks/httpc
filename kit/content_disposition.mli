(** [Content-Disposition] headers, which give the name of a file to download
    (RFC 6266 and RFC 8187). *)

val filename : string -> string option
(** The file name in the value of a [Content-Disposition] header. If there are
    both a [filename*], which can hold any character, and a [filename], it is
    the first.

    Do not use the result directly as a path. The other side chose it, and it
    can be ["../../etc/passwd"], or contain control characters or invalid UTF-8.
    {!basename} returns a safe name. *)

val basename : string -> string option
(** [basename name] is the part of [name] after its last [/] or backslash, if it
    is safe to use as the name of a file in a directory of your choice. It is
    [None] if this part is empty, [.] or [..], contains a control character, or
    is not valid UTF-8. It does not check for the names that a system reserves,
    such as [CON] or [NUL] on Windows. *)

val attachment : ?filename:string -> unit -> string
(** Builds an [attachment] [Content-Disposition] header value, adding
    [filename] (and RFC 8187 [filename*] for non-ASCII names). *)

val inline : ?filename:string -> unit -> string
(** Builds an [inline] [Content-Disposition] header value. *)
