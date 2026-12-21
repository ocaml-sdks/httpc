(** Conditional requests (RFC 9110, section 13) for a client's cache of
    responses: which validators to send for a stored response, how a [304]
    refreshes it, and which responses to store. Where and how long
    responses are kept is the caller's. *)

val revalidates : Headers.t -> bool
(** Whether a request already has [If-None-Match] or [If-Modified-Since]:
    its sender validates itself, and the cache leaves it alone. *)

val validators : Headers.t -> Headers.t
(** [validators stored] is the headers that ask whether the stored
    response, of headers [stored], is still current: [If-None-Match] with
    its [ETag], or else [If-Modified-Since] with its [Last-Modified], or
    none. *)

val refresh : stored:Headers.t -> Headers.t -> Headers.t
(** [refresh ~stored headers] is the headers of the stored response after
    a [304] of headers [headers] (RFC 9111, section 4.3.4): the [304]'s, but
    for [Content-Length] and [Transfer-Encoding], which describe its own
    empty body, and the stored ones that it does not replace. *)

val no_store : Headers.t -> bool
(** Whether a response's [Cache-Control] headers, which are one list, have
    the [no-store] directive. *)

val storable : status:int -> Headers.t -> bool
(** Whether a response to a [GET], of status [status] and headers
    [headers], is worth storing to revalidate later: a 2xx without
    [no-store], with an [ETag] or a [Last-Modified]. *)
