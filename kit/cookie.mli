(** HTTP cookies (RFC 6265): client [Set-Cookie] parsing and in-memory jar,
    plus server [Cookie] parsing and [Set-Cookie] formatting. *)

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
  (** An in-memory RFC 6265 cookie jar. Safe to share across threads and
      OCaml 5 domains. *)

  val create : ?public_suffix:(string -> bool) -> unit -> jar
  (** [create ?public_suffix ()] creates an empty cookie jar.

      Without [public_suffix], the [Domain] attribute is still checked
      against the request host and every accepted cookie is stored as
      host-only (sent back only to the exact host that set it), preventing a
      server from setting cookies for a public suffix such as ["co.uk"].

      The jar enforces RFC 6265bis "leave Secure cookies alone" (plain
      [http://] responses cannot set or overwrite [Secure] cookies, nor
      set one of the same name on a longer path, which would be sent
      first), the [__Secure-] and [__Host-] prefixes (a cookie so named
      must be [Secure], and for [__Host-], without [Domain] and with
      an explicit [Path=/]), refuses a [Domain] with a final dot, and
      bounds memory to at most 4096 bytes for a cookie's name and value, 1024
      for its path, 50 cookies per domain, and 3000 cookies total. [SameSite] is parsed and exposed on {!t} but
      not enforced by this non-browser jar. *)

  val store : jar -> now:float -> url:string -> Headers.t -> unit
  (** Extracts all [Set-Cookie] headers from [headers] and stores them in
      [jar] for [url] at timestamp [now]. *)

  val header : jar -> now:float -> url:string -> string option
  (** Computes the [Cookie] request header value for [url] at timestamp
      [now], or [None] if no cookie matches. *)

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
    {!Date.to_string}'s range. *)
