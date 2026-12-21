(** HTTP redirect rules (RFC 9110 §15.4).

    Pure decision functions shared by sessions and custom runners: computes
    the next request (method, resolved target URL, sanitized headers and
    body) without doing any I/O. *)

type 'body request = {
  meth : Method.t;
  url : string;
  headers : Headers.t;
  body : 'body option;
}

type policy = {
  max : int;  (** Maximum number of redirects to follow (default [5]). *)
  post_to_get : bool;
      (** Whether a [301] or [302] after a [POST] becomes a [GET] without the
          body, as browsers do (default [true]). With [false], the method and
          the body stay, as for a [307] or [308]: what GitHub's API asks, and
          safer for an API, where a [POST] that became a [GET] may succeed
          without doing what was asked. *)
  credentials : string list;
      (** Lowercase substrings of header names stripped when redirecting
          across origins. Defaults to {!default_credentials} (matching
          httpc's [sensitive_headers]). *)
}

val default_credentials : string list
(** [["authorization"; "cookie"; "key"; "token"; "secret"; "password";
    "session"]]. *)

val default : policy
(** [{ max = 5; post_to_get = true; credentials = default_credentials }]. *)

val is_redirect : int -> bool
(** [true] for [301], [302], [303], [307], and [308]. *)

val next :
  policy ->
  'b request ->
  status:int ->
  headers:Headers.t ->
  ('b request option, [ `Downgrade | `Bad_location of string ]) result
(** [next policy req ~status ~headers] decides the next request after a
    response:
    - Returns [Ok None] when [status] is not a redirect or has no [Location]
      header.
    - Returns [Error `Downgrade] when [req.url] is [https://] and the
      resolved target is [http://]: always, since the request, the URL and
      the response would then go in clear. A program that must follow one
      reads the [Location] itself.
    - Returns [Error (`Bad_location loc)] when [Location] cannot be resolved
      to a valid [http] or [https] URL.
    - On [303] (but after a [GET] or [HEAD]), or on [301]/[302] after a
      [POST] when [policy.post_to_get], switches method to [`GET], drops
      [body] and body-describing headers ([Content-Length], [Content-Type],
      [Content-Encoding], [Content-Language], [Content-Location],
      [Content-Range], [Transfer-Encoding]).
    - Otherwise, preserves method and body.
    - Across origins ({!Url.same_origin} is [false]), strips any header whose
      lowercase name contains one of [policy.credentials], and strips [Host].
    - Always strips [Host] when the target authority changes. *)
