(** [multipart/form-data] encoding and parsing (RFC 7578).

    The boundary is supplied by the caller so {!Navette_kit} needs no random
    number generator. *)

type part = {
  name : string;
  filename : string option;
      (** As the peer sent it: see {!Content_disposition.basename} before
          using it as a path. *)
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
