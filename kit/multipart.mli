(** [multipart/form-data] encoding and parsing (RFC 7578).

    The caller chooses the boundary, the text that separates the parts. It must
    not appear in the data, so a random one is best. *)

type part = {
  name : string;
  filename : string option;
      (** In a parsed body, this is what the other side sent. Do not use it
          directly as a path: see {!Content_disposition.basename}. *)
  content_type : string option;
  data : string;
}

val encode : boundary:string -> part list -> string * string
(** [encode ~boundary parts] returns [(content_type, body)], where
    [content_type] is ["multipart/form-data; boundary=..."] (quoting
    [boundary] if it is not an HTTP token). Raises [Invalid_argument] if
    [boundary] is empty, longer than 70 characters, ends with a space or contains
    invalid characters, if a part's [content_type] is not a valid header value, or if
    any part's [data] contains ["--"] followed by [boundary].

    Names and filenames are written as browsers write them: ['"'], CR and LF
    as [%22], [%0D] and [%0A], and every other byte as it is, backslashes
    included. *)

(** {1 Piece by piece}

    To send a body without holding it all in memory, write for each part its
    {!part_header}, its data and {!part_end}, then {!closing} once. Nothing
    checks that the data does not contain the boundary: use a long random one.
    [navette-httpc-session] does this for streamed parts. *)

val content_type : boundary:string -> string
(** The [Content-Type] of the body, as {!encode} returns it. Raises
    [Invalid_argument] if [boundary] is not valid, as do the functions below. *)

val part_header :
  boundary:string ->
  ?filename:string ->
  ?content_type:string ->
  string ->
  string
(** [part_header ~boundary name] is what comes before the data of the part
    [name]: the boundary, the part's headers and an empty line. Raises
    [Invalid_argument] if [content_type] is not a valid header value. *)

val part_end : string
(** What comes after the data of each part: a line break. *)

val closing : boundary:string -> string
(** The end of the body, after the last part. *)

(** {1 Reading} *)

val boundary_of_content_type : string -> string option
(** Extracts the [boundary] parameter from a [multipart/*] [Content-Type]
    header value. Returns [None] if the media type is not [multipart/*] or
    has no valid non-empty boundary. A boundary that contains [=] is accepted
    without the quotes that it should have, since some clients send it so. *)

val parse : boundary:string -> string -> (part list, string) result
(** Parses a [multipart/form-data] body delimited by [boundary]. Returns
    [Error msg] if the framing or part headers are malformed.

    Names and filenames are read as fetch's [formData] reads them: a
    backslash is a character, not an escape, and [%22], [%0D] and [%0A] are
    decoded, but no other escape. A literal [%22] in a name thus reads as
    ['"'], as it does for browsers. [filename*], which RFC 7578 forbids, is
    ignored.

    Some clients write a quote as a backslash and a quote instead, and a
    backslash as two. If a part's [Content-Disposition] has such a quote, and is
    well formed when read so, its values are read so. What browsers write never
    is.

    Text before the first boundary is ignored, but text after it, on the same
    line, is an error. *)

(** A parser that takes the body piece by piece, for files too large to hold in
    memory. It accepts the same bodies as {!parse}, except that it limits the
    size of the headers. *)
module Parser : sig
  type t

  type header = {
    name : string;
    filename : string option;
        (** What the other side sent: see the [filename] of {!type-part}. *)
    content_type : string option;
  }

  type event =
    | Part of header  (** A part starts. *)
    | Data of string
        (** The next piece of the part's data, never empty. A part without data
            has none. *)
    | Part_end  (** The part is complete. *)

  val create : ?max_header_size:int -> boundary:string -> unit -> t
  (** [create ~boundary ()] is a new parser. [max_header_size] limits the bytes
      of the headers of each part, 16 KiB by default. The parser never keeps
      more than that, plus a delimiter. Raises [Invalid_argument] if [boundary]
      is not valid or [max_header_size] is negative. *)

  val feed : t -> string -> (event list, string) result
  (** [feed p chunk] gives the parser the next piece of the body, which may be
      cut anywhere, and returns what it contains, in order. If the body is
      malformed after some events, they are returned first, and the next call to
      {!feed} or {!finish} returns the error. *)

  val finish : t -> (unit, string) result
  (** [finish p] says that the body has ended. It is an error if its closing
      boundary has not come: the last part may be cut short. *)
end
