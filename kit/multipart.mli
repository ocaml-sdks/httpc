(** [multipart/form-data] encoding and parsing (RFC 7578).

    The boundary is supplied by the caller so {!Navette_kit} needs no random
    number generator. *)

type part = {
  name : string;
  filename : string option;
  content_type : string option;
  data : string;
}

val encode : boundary:string -> part list -> string * string
(** [encode ~boundary parts] returns [(content_type, body)], where
    [content_type] is ["multipart/form-data; boundary=..."] (quoting
    [boundary] if it is not an HTTP token). Raises [Invalid_argument] if
    [boundary] is empty, longer than 70 characters, or contains invalid
    characters, if a part's [content_type] is not a valid header value, or if
    any part's [data] contains ["--"] followed by [boundary]. *)

val boundary_of_content_type : string -> string option
(** Extracts the [boundary] parameter from a [multipart/*] [Content-Type]
    header value. Returns [None] if the media type is not [multipart/*] or
    has no valid non-empty boundary. *)

val parse : boundary:string -> string -> (part list, string) result
(** Parses a [multipart/form-data] body delimited by [boundary]. Returns
    [Error msg] if the framing or part headers are malformed. *)
