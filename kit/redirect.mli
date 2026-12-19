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
  downgrade : bool;
      (** Whether to allow [https://] to [http://] redirects (default
          [false]). *)
  credentials : string list;
      (** Lowercase substrings of header names stripped when redirecting
          across origins. Defaults to {!default_credentials} (matching
          httpc's [sensitive_headers]). *)
}

val default_credentials : string list
(** [["authorization"; "cookie"; "key"; "token"; "secret"; "password";
    "session"]]. *)

val default : policy
(** [{ max = 5; downgrade = false; credentials = default_credentials }]. *)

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
    - Returns [Error `Downgrade] when [req.url] is [https://], the resolved
      target is [http://], and [policy.downgrade] is [false].
    - Returns [Error (`Bad_location loc)] when [Location] cannot be resolved
      to a valid [http] or [https] URL.
    - On [303], or on [301]/[302] for [POST], switches method to [`GET],
      drops [body] and body-describing headers ([Content-Length],
      [Content-Type], [Content-Encoding], [Content-Language],
      [Content-Location], [Transfer-Encoding]).
    - On [307]/[308] (and [301]/[302] for non-[POST]), preserves method and
      body.
    - Across origins ({!Url.same_origin} is [false]), strips any header whose
      lowercase name contains one of [policy.credentials], and strips [Host].
    - Always strips [Host] when the target authority changes. *)
