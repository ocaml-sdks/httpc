(** Range requests (RFC 9110, section 14), for a server: a client asks for a
    part of a file, to resume a download or to move in a video.

    A response that can be asked for in parts should have
    [Accept-Ranges: bytes]. For the conditions of the request, see
    {!Conditional.check}. *)

type t = {
  first : int64;  (** The first byte, from 0. *)
  last : int64;  (** The last one, which is included. *)
}

val length : t -> int64

val of_request :
  ?etag:string ->
  ?last_modified:float ->
  length:int64 ->
  Method.t ->
  Headers.t ->
  [ `Full | `Partial of t | `Unsatisfiable ]
(** What to send of a file of [length] bytes:

    - [`Full]: all of it, with a [200], as if the request had no [Range]. This
      is so if it has none, if it is not a [GET], if its [If-Range] header is not
      for the current version, of which [etag] and [last_modified] are the
      validators (see {!Conditional.if_range}), and in the cases of {!parse};
    - [`Partial range]: these bytes, with a [206 Partial Content] and a
      [Content-Range] header that {!content_range} makes;
    - [`Unsatisfiable]: nothing, with a [416 Range Not Satisfiable] and a
      [Content-Range] header that {!unsatisfiable} makes.

    Raises [Invalid_argument] if [length] is negative. *)

val parse : length:int64 -> string -> [ `Full | `Partial of t | `Unsatisfiable ]
(** The same for the value of a [Range] header. The result is [`Full] if the
    value is not valid, is not in bytes, or asks for several ranges, since a
    server may ignore the header. The range is cut at the end of the file. The
    last bytes of an empty file ([bytes=-5]) are [`Full].
    Raises [Invalid_argument] if [length] is negative. *)

val content_range : length:int64 -> t -> string
(** [bytes 0-99/1000], for the [Content-Range] header of a [206]. *)

val unsatisfiable : length:int64 -> string
(** [bytes */1000], for that of a [416]. *)
