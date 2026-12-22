(** Conditional requests (RFC 9110, section 13), for a client that stores
    responses. The client asks the server whether a stored response is still
    current, and the server answers [304 Not Modified] if it is. These functions
    say which headers to send, what a [304] changes in the stored response, and
    which responses to store. The caller stores them. *)

val revalidates : Headers.t -> bool
(** Whether a request already has an [If-None-Match] or an [If-Modified-Since]
    header. A cache should not change such a request. *)

val validators : Headers.t -> Headers.t
(** [validators stored] is the headers to send to ask whether a stored response
    is still current, where [stored] is the headers of that response:
    [If-None-Match] with its [ETag], or else [If-Modified-Since] with its
    [Last-Modified], or none. *)

val refresh : stored:Headers.t -> Headers.t -> Headers.t
(** [refresh ~stored headers] is the new headers of a stored response, after a
    [304] whose headers are [headers] (RFC 9111, section 4.3.4). The headers of
    the [304] replace the stored ones of the same name, except [Content-Length]
    and [Transfer-Encoding], which describe the empty body of the [304]. *)

val no_store : Headers.t -> bool
(** Whether the [Cache-Control] headers of a response contain [no-store], which
    forbids storing it. *)

val storable : status:int -> Headers.t -> bool
(** Whether a response to a [GET], of status [status] and headers
    [headers], is worth storing to revalidate later: a 2xx without
    [no-store], with an [ETag] or a [Last-Modified]. *)
