(** HTTP redirect rules (RFC 9110 §15.4).

    {!next} says which request to send after a redirect, and removes from it
    what the new server must not see. It sends nothing itself.

    An origin is a scheme, a host and a port. *)

type 'body request = {
  meth : Method.t;
  url : string;
  headers : Headers.t;
  body : 'body option;
}

type policy = {
  max : int;  (** Maximum number of redirects to follow (default [5]). *)
  credentials : string list;
      (** Which headers contain credentials: those whose name, in lowercase,
          contains one of these strings. They are not sent to another origin.
          The default is {!default_credentials}, the same as httpc's
          [sensitive_headers]. *)
  cross_origin_body : bool;
      (** Whether a redirect may send the request's body to another origin.
          [false] by default, because a body often contains a secret, such as a
          password in a form, and any server that you reach by mistake could
          redirect it elsewhere. Browsers and curl do send the body again after
          a [307] or a [308]. Set this to [true] to do the same. *)
}

val default_credentials : string list
(** [["auth"; "cookie"; "key"; "token"; "secret"; "password"; "session";
    "signature"]]: [auth] covers [Authorization], [Proxy-Authorization],
    [X-Auth] and [Authentication]. *)

val default : policy
(** [{ max = 5; credentials = default_credentials; cross_origin_body =
    false }]. Change it with [{ default with max = 10 }]: later versions may add
    fields. *)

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
(** [next policy req ~status ~headers] is the request to send after the response
    to [req], given the status and the headers of this response.

    It is [Ok None] if the response is not a redirect, or has no [Location]
    header. Otherwise, the new request is made as follows:

    - After a [303], unless the method was [GET] or [HEAD], it becomes [`GET].
      The body is dropped, with the headers that describe it ([Content-Length],
      [Content-Type], [Content-Encoding], [Content-Language],
      [Content-Location], [Content-Range] and [Transfer-Encoding]).
    - After any other redirect, the method and the body stay the same. Browsers
      change a [POST] into a [GET] after a [301] or a [302]. But with an API,
      the [GET] could succeed without doing what the [POST] asked for, and
      GitHub's API requires the same request to be sent again.
    - To another origin ({!Url.same_origin}), the headers that contain
      credentials are removed.
    - [Host] is removed when the host or the port changes.

    These redirects are refused:

    - [Error `Downgrade]: from [https://] to [http://]. The request and the
      response would no longer be encrypted. No setting allows it. A program
      that must follow such a redirect can read [Location] itself.
    - [Error (`Bad_location loc)]: [Location] does not give a valid [http] or
      [https] URL.
    - [Error `Cross_origin_body]: the request would send its body to another
      origin, and [policy.cross_origin_body] is [false]. *)
