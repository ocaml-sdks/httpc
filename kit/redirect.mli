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
  credentials : string list;
      (** Lowercase substrings of header names stripped when redirecting
          across origins. Defaults to {!default_credentials} (matching
          httpc's [sensitive_headers]). *)
  cross_origin_body : bool;
      (** Whether a redirect to another origin may carry the request's
          body (default [false]). A body often holds a secret, such as an
          OAuth client secret or a password in a form, and a redirect
          names its target: a wrong host name, or a server that redirects
          elsewhere, would get it. Browsers and curl send it again on
          [307] and [308]; set this to do the same. *)
}

val default_credentials : string list
(** [["auth"; "cookie"; "key"; "token"; "secret"; "password"; "session";
    "signature"]]: [auth] covers [Authorization], [Proxy-Authorization],
    [X-Auth] and [Authentication]. *)

val default : policy
(** [{ max = 5; credentials = default_credentials; cross_origin_body =
    false }]. *)

val is_credential : policy -> string -> bool
(** Whether a header of this name holds a credential, by the policy's
    [credentials]. *)

val is_redirect : int -> bool
(** [true] for [301], [302], [303], [307], and [308]. *)

val next :
  policy ->
  'b request ->
  status:int ->
  headers:Headers.t ->
  ( 'b request option,
    [ `Downgrade | `Bad_location of string | `Cross_origin_body ] )
  result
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
    - On [303] (but after a [GET] or [HEAD]), switches method to [`GET],
      drops [body] and body-describing headers ([Content-Length],
      [Content-Type], [Content-Encoding], [Content-Language],
      [Content-Location], [Content-Range], [Transfer-Encoding]).
    - Otherwise, preserves method and body, after a [301] or [302] too.
      Browsers turn a [POST] into a [GET] there, but for an API, a [POST]
      that became a [GET] may succeed without doing what was asked, and
      GitHub's API asks that the request be sent again as it was.
    - Returns [Error `Cross_origin_body] when the next request would carry
      a body ([body] is not [None]) to another origin, unless
      [policy.cross_origin_body]. After a [303], which drops the body,
      the redirect is followed.
    - Across origins ({!Url.same_origin} is [false]), strips any header whose
      lowercase name contains one of [policy.credentials], and strips [Host].
    - Always strips [Host] when the target authority changes. *)
