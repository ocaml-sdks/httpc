(** HTTP cookies (RFC 6265). For a client, a jar that stores the cookies it
    receives. For a server, functions to read the cookies of a request and to
    set new ones. *)

type same_site = [ `Strict | `Lax | `None ]

type t
(** A parsed cookie from a [Set-Cookie] header. *)

val name : t -> string
val value : t -> string
val domain : t -> string
val host_only : t -> bool
val path : t -> string
val expires : t -> float option
val secure : t -> bool
val http_only : t -> bool
val same_site : t -> same_site option

val parse : now:float -> url:string -> string -> t option
(** [parse ~now ~url set_cookie] parses a [Set-Cookie] response header value
    received from [url] at Unix timestamp [now]. Returns [None] if [url] is
    invalid or the header has no valid [name=value] pair. An attribute whose
    value is longer than 1024 bytes is ignored, as RFC 6265bis asks. *)

module Jar : sig
  type jar
  (** The cookies that a client has received, in memory. Several threads and
      domains can share a jar. *)

  val create : ?public_suffix:(string -> bool) -> unit -> jar
  (** [create ()] is an empty jar.

      {b Domains.} A server can use the [Domain] attribute to share a cookie
      between several hosts, such as all those under [example.com]. But it must
      not do so for a public suffix such as [co.uk], whose hosts belong to
      different people. [public_suffix] says whether a domain is one. Without
      it, the jar cannot tell, so it sends each cookie back only to the exact
      host that set it. In both cases, a cookie whose [Domain] does not match
      the host, or ends with a dot, is refused.

      {b Secure cookies.} The jar follows RFC 6265bis. A response over [http://]
      cannot set or replace a [Secure] cookie, nor set one of the same name on a
      longer path, which would be sent first. A cookie whose name starts with
      [__Secure-] or [__Host-] must be [Secure]. With [__Host-], it must also
      have [Path=/] and no [Domain].

      {b Limits.} A cookie may have 4096 bytes for its name and value, and 1024
      for its path. The jar holds at most 50 cookies for a domain, and 3000 in
      total. Past a limit, the oldest one goes, and a [Secure] cookie only when
      no other is left.

      The jar does not use the [SameSite] attribute, which only makes sense in a
      browser. {!val-same_site} returns it. *)

  val store : jar -> now:float -> url:string -> Headers.t -> unit
  (** [store jar ~now ~url headers] stores the cookies in the [Set-Cookie]
      headers of a response from [url]. [now] is the current time, in seconds
      since the epoch. *)

  val header : jar -> now:float -> url:string -> string option
  (** The value of the [Cookie] header to send to [url] at the time [now], or
      [None] if no cookie matches. *)

  val clear : jar -> unit
  (** Removes all cookies from [jar]. *)
end

val parse_header : string -> (string * string) list
(** Parses a client [Cookie] request header value (["a=1; b=2"]) into
    [(name, value)] pairs, preserving order. *)

val set_cookie :
  ?max_age:int ->
  ?expires:float ->
  ?domain:string ->
  ?path:string ->
  ?secure:bool ->
  ?http_only:bool ->
  ?same_site:same_site ->
  string ->
  string ->
  string
(** [set_cookie name value] formats a [Set-Cookie] response header value.
    Raises [Invalid_argument] if [name] is not a valid token, [value] is not
    a valid RFC 6265 [cookie-value] (e.g. contains whitespace, [';'], [','],
    ['\\'], or control characters), [domain] is not an ASCII hostname, [path]
    contains [';'] or control characters, or [expires] is outside
    {!Date.to_string}'s range.

    [secure] is [true] by default, so that clients never send the cookie
    unencrypted. They also ignore a [Secure] cookie that comes from an
    [http://] URL, except, in some browsers, one of [localhost]: pass
    [~secure:false] if the server does not use TLS.

    [http_only] is [true] by default, so that the scripts of a web page
    cannot read the cookie. Pass [~http_only:false] for a cookie that they
    need. *)
