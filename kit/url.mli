(** Absolute http and https URLs, read to send a request, or to read the
    target of one that came in absolute form. A URL is not printed back
    from its parts: the target is kept as it was written.

    URLs are plain strings so that percent-encoding is never normalized behind
    the caller's back (e.g. for signed requests) and {!Navette_kit} has no
    external dependencies. Callers using the [uri] opam package can pass
    [Uri.to_string u] (without [userinfo], which {!parse} refuses) and parse
    results back with [Uri.of_string] (note that a server target starting with
    ["//"] is treated as a scheme-relative host by [Uri.of_string]; use
    {!Query} for server targets). *)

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
(** Whether two URLs share the same scheme, host and port. [false] if either
    URL is invalid. *)

val resolve : base:string -> string -> string option
(** [resolve ~base ref] resolves a URI reference [ref] (such as a [Location]
    header or a relative path against a session's base URL) against an
    absolute http or https [base] URL, following RFC 3986 §5.2. Returns
    [None] if [base] is invalid or the resolved URL is not a valid http or
    https URL. Preserves percent-encoding without re-encoding. *)

val secret_params : string list
(** Query parameters that commonly carry credentials: [key], [api_key],
    [apikey], [access_token], [token], [upload_id], [signature], [sig],
    AWS's and Google's signed-URL parameters ([x-amz-signature],
    [x-amz-credential], [x-amz-security-token], [x-goog-signature],
    [x-goog-credential]), [client_secret], [password], [secret],
    [api-key], [auth], [jwt], and OAuth's [code], [refresh_token] and
    [id_token]. *)

val redact : ?params:string list -> string -> string
(** [redact url] is [url] for a log: the userinfo of its authority
    ([user:password\@]) replaced by [REDACTED], and so are the values of the
    parameters named in [params] (by default {!secret_params}), compared in
    any case after percent-decoding, in the query and in the fragment,
    separated by [&] or [;]. It works on the text, so
    that a URL that does not parse is redacted too. *)
