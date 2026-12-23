(** Conditional requests (RFC 9110, section 13).

    {1 For a client that stores responses}

    The client asks the server whether a stored response is still current, and
    the server answers [304 Not Modified] if it is. These functions say which
    headers to send, what a [304] changes in the stored response, and which
    responses to store. The caller stores them. *)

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

(** {1 For a server}

    What the conditions of a request ask of the current version of what its
    target names, such as a file. [etag] is the entity tag of that version, as
    the [ETag] header gives it, with its quotes, and [last_modified] is its
    date, as a Unix time. Give those that the response has. A condition on a
    date is ignored if [last_modified] is not given, or if its date is not
    valid.

    {[
      match Conditional.check ~etag ~last_modified req.meth req.headers with
      | `Precondition_failed -> (* 412 *)
      | `Not_modified -> (* 304, with the same ETag *)
      | `Proceed -> (
          match
            Range.of_request ~etag ~last_modified ~length req.meth req.headers
          with
          | `Full -> (* 200 *)
          | `Partial range ->
              (* 206, with [Range.content_range ~length range] *)
          | `Unsatisfiable ->
              (* 416, with [Range.unsatisfiable ~length] *))
    ]} *)

val check :
  ?exists:bool ->
  ?etag:string ->
  ?last_modified:float ->
  Method.t ->
  Headers.t ->
  [ `Proceed | `Not_modified | `Precondition_failed ]
(** What to do with a request, from its [If-Match], [If-Unmodified-Since],
    [If-None-Match] and [If-Modified-Since] headers, in the order of RFC 9110,
    section 13.2.2: go on, or answer [304 Not Modified] or
    [412 Precondition Failed]. Call it when the response would otherwise be a
    success, and before the request changes anything.

    [exists] is whether there is a current version, [true] by default. With
    [false], [If-Match] always fails, and [If-None-Match: *], with which a client
    creates a file without replacing one, always holds.

    To be sure that nothing changes between this check and what the request does
    is up to the caller. *)

val not_modified : ?etag:string -> ?last_modified:float -> Headers.t -> bool
(** Whether a [GET] or a [HEAD] is to get a [304], from [If-None-Match], or,
    without it, from [If-Modified-Since]. {!check} includes this. *)

val if_range : ?etag:string -> ?last_modified:float -> Headers.t -> bool
(** Whether the [If-Range] header, if there is one, lets the [Range] header
    apply. {!Range.of_request} includes this. The tag must be the same, and not
    weak, or the date exactly [last_modified]. A date does not tell apart two
    versions of the same second: if this can happen, do not give
    [last_modified]. *)
