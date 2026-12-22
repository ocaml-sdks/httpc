(** Absolute http and https URLs.

    URLs are plain strings. {!parse} reads the parts of a URL, but nothing here
    builds a URL back from its parts, because the result could be written
    differently. A signed request, for instance, needs its URL to stay exactly
    as it was.

    If you use the [uri] package, pass [Uri.to_string u], without a user or a
    password, which {!parse} refuses. Do not use [Uri.of_string] on the target
    of a request that a server received: if it starts with ["//"], [Uri] takes
    the first part of the path for a host. Use {!Query.split_target} and
    {!Query.of_target} instead. *)

type t = {
  https : bool;
  host : string;  (** In lowercase, without the brackets of an IPv6 address. *)
  port : int;  (** As written, or 80 or 443. *)
  target : string;
      (** The path and the query, as written, without the fragment: ["/"]
          at least. *)
  authority : string;  (** The host and port as written, for [Host]. *)
}

val parse : string -> (t, string) result
(** The parts of an http or https URL. The error says what is wrong
    without quoting the URL, whose query may hold a secret.

    A URL with a user and a password ([user:password@host]) is refused:
    credentials go in headers. So is a host with characters that a URL
    does not allow there: a host in another script goes in its ASCII form
    (punycode). And so is a target with spaces or control characters,
    which would end a request's first line: they go percent-encoded. *)

val is_authority : string -> bool
(** The characters of a URL's host and port (RFC 3986's authority), in
    ASCII. *)

val is_target : string -> bool
(** No space or ASCII control character (bytes [<= 0x20] or [0x7F]): what a
    request's target may hold without ending its line. Bytes from [0x80] are
    allowed, matching {!Headers.is_value}. *)

val origin : string -> (string * string * int) option
(** [(scheme, host, port)] of an http or https URL, with [scheme] and [host]
    in lowercase and [port] defaulting to 80 or 443. [None] if the URL is
    not a valid http or https URL. *)

val same_origin : string -> string -> bool
(** Whether two URLs have the same scheme, host and port. [false] if one of them
    is not valid. *)

val resolve : base:string -> string -> string option
(** [resolve ~base ref] is the absolute URL that [ref] means when it appears in
    the page or the response at [base] (RFC 3986 §5.2). [ref] can be a relative
    path or a whole URL, such as the value of a [Location] header.
    Percent-encoding is left as it is. The result is [None] if [base] or the
    result is not a valid http or https URL. *)

val secret_params : string list
(** The names of query parameters that often contain a secret: [key], [api_key],
    [apikey], [access_token], [token], [upload_id], [signature], [sig], AWS's
    and Google's signed-URL parameters ([x-amz-signature], [x-amz-credential],
    [x-amz-security-token], [x-goog-signature], [x-goog-credential]),
    [client_secret], [password], [secret], [api-key], [auth], [jwt], and OAuth's
    [code], [refresh_token] and [id_token]. *)

val redact : ?params:string list -> string -> string
(** [redact url] is [url] without its secrets, for a log. [REDACTED] replaces
    the user and the password, and the values of the parameters named in
    [params] ({!secret_params} by default), in the query and in the fragment.
    The names are compared in any case, once percent-decoded. This also works on
    a URL that is not valid. *)
