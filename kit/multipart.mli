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
    [boundary] is empty, longer than 70 characters, or contains invalid
    characters, if a part's [content_type] is not a valid header value, or if
    any part's [data] contains ["--"] followed by [boundary].

    Names and filenames are written as browsers write them: ['"'], CR and LF
    as [%22], [%0D] and [%0A], and every other byte as it is, backslashes
    included. *)

(** {1 Piece by piece}

    To send a body without holding it all in memory, write for each part its
    {!part_header}, its data and {!part_end}, then {!closing} once. Nothing
    checks that the data does not contain the boundary: use a long random one.
    [httpc-session] does this for streamed parts. *)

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
    has no valid non-empty boundary. *)

val parse : boundary:string -> string -> (part list, string) result
(** Parses a [multipart/form-data] body delimited by [boundary]. Returns
    [Error msg] if the framing or part headers are malformed.

    Names and filenames are read as fetch's [formData] reads them: a
    backslash is a character, not an escape, and [%22], [%0D] and [%0A] are
    decoded, but no other escape. A literal [%22] in a name thus reads as
    ['"'], as it does for browsers. [filename*], which RFC 7578 forbids, is
    ignored. *)
