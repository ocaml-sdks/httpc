(** Proxies: which one a request goes through, as libcurl reads them from
    the environment, the bytes of a CONNECT exchange, and those of SOCKS5.
    The client ({!Httpc.Client}) uses them; they do no I/O.

    The client uses TLS to talk to https:// proxies, but not to http://,
    socks5:// and socks5h:// ones. *)

(** Where the proxies come from. *)
type config =
  | From_env
      (** From the environment, as libcurl reads it: [http_proxy] for http
          URLs (in lowercase only), [https_proxy] or [HTTPS_PROXY] for
          https URLs, else [all_proxy] or [ALL_PROXY]; and [no_proxy] or
          [NO_PROXY] for the hosts to reach directly. The lowercase name
          comes first, and an empty variable counts as unset. *)
  | No_proxy  (** Every request goes directly. *)
  | Proxy of { url : string; no_proxy : string }
      (** Every request goes through the proxy at [url], but those to the
          hosts that [no_proxy] gives, a list as [NO_PROXY]'s. The
          environment is not read. *)

(** The kinds of proxies, by the scheme of their URL. *)
type kind =
  | Http  (** [http://]: without TLS; CONNECT for tunnels. *)
  | Https
      (** [https://]: over TLS, whose certificate is checked as a server's,
          for the proxy's name, with ALPN [http/1.1] only; then as [Http]
          inside it. *)
  | Socks5
      (** [socks5://]: SOCKS5 without TLS. The client resolves the host's
          name. *)
  | Socks5h  (** [socks5h://]: the same, the name resolved by the proxy. *)

type t = private {
  kind : kind;
  host : string;  (** Without the brackets of an IPv6 address. *)
  port : int;
  authorization : string option;
      (** [Http] and [Https]: the value of [Proxy-Authorization], from the
          URL's user and password: [Basic], sent without waiting for a
          407. *)
  credentials : (string * string) option;
      (** [Socks5] and [Socks5h]: the user and the password, decoded, for
          RFC 1929's authentication. *)
  key : string;
      (** The kind, the host, the port and the credentials, for a pool. *)
}

val of_url : string -> (t, string) result
(** [of_url url]: the proxy at [url],
    [[scheme://][user[:password]@]host[:port]], where the scheme is [http]
    (when there is none), [https], [socks5] or [socks5h], the user and the
    password are percent-encoded, and the port is 1080 by default, 443 for
    https, as with libcurl. What follows the host and the port is ignored.
    Another scheme, such as socks4, is an error, as is a SOCKS5 user or
    password longer than 255 bytes, or a password without a user. The
    messages do not quote the URL, which may hold a password. *)

val no_proxy : string -> host:string -> bool
(** [no_proxy list ~host]: whether [list], as [NO_PROXY]'s, says to reach
    [host] directly. It is a list of names and addresses, separated by
    commas, with blanks around them or not; or ["*"] alone, for all hosts.
    A name matches itself and the names that end with a dot then it, a dot
    at its start or its end aside, in any case: [example.com] and
    [.example.com] both match [example.com] and [www.example.com], not
    [notexample.com]. An address matches an address, IPv6 without
    brackets, and may have a number of bits ([192.168.0.0/16]); names
    never match addresses, nor addresses names. Entries have no port:
    [example.com:443] matches no name. As with libcurl, a blank followed by
    something other than a comma ends the list. *)

val resolve :
  ?getenv:(string -> string option) ->
  config ->
  https:bool ->
  host:string ->
  (t option, string) result
(** [resolve config] reads the environment, with [getenv]
    ([Sys.getenv_opt] by default), once; the function it returns says
    which proxy, if any, a request for an http or https URL to [host] goes
    through. A host that [NO_PROXY] gives goes directly, even when the
    proxy's URL is not valid; otherwise such a URL is an error. *)

(** {1 CONNECT} *)

val authority : host:string -> port:int -> string
(** [host:port], with brackets around an IPv6 address. *)

val connect_request : t -> host:string -> port:int -> string
(** The CONNECT request (RFC 9110 §9.3.6, RFC 9112 §3.2.3) for a tunnel to
    [host] and [port], with its [Host] header and the proxy's
    credentials, if any. *)

type reader
(** The proxy's answer, as it arrives. *)

val reader : unit -> reader

val max_head : int
(** The largest answer's head, as the client's limit on a response's
    head. *)

val feed :
  reader ->
  string ->
  [ `More  (** The head is not whole yet. *)
  | `Established of string
    (** A 2xx: the tunnel is open. The bytes after its head come from the
        host. *)
  | `Refused of int  (** Another status; what follows its head is not read. *)
  | `Malformed of string
    (** Not an HTTP/1 status line, or a head larger than {!max_head}, with
        the interim answers (1xx) before it, which are skipped. *)
  ]
(** Adds bytes from the proxy. A 2xx's [Content-Length] and
    [Transfer-Encoding] are ignored, as RFC 9110 asks: the tunnel starts
    after its head. *)

(** {1 SOCKS5}

    RFC 1928, with no authentication or, when the proxy's URL gives them, a
    user and a password (RFC 1929). The client offers both then, and takes
    the proxy's choice. *)

type socks
(** A SOCKS5 exchange, as it goes. *)

val socks_start :
  t ->
  ?address:Ipaddr.t ->
  host:string ->
  port:int ->
  unit ->
  (socks * string, string) result
(** [socks_start p ~host ~port ()] starts the exchange for a connection to
    [host] and [port]: the bytes to send first. The host goes as [address]
    if given (the client resolved it, for [Socks5]), else as an address if
    it is one, else as a name, for the proxy to resolve. A name longer than
    255 bytes is an error. *)

val socks_feed :
  socks ->
  string ->
  [ `More  (** The answer is not whole yet. *)
  | `Send of string  (** Send these bytes, then read on. *)
  | `Established of string
    (** The proxy connected: the tunnel is open. The bytes after its reply
        come from the host. *)
  | `Failed of string
    (** The proxy refused, by its reply's code or the authentication, or
        sent what SOCKS5 does not allow, bytes after an answer that is not
        the last included. *)
  ]
(** Adds bytes from the proxy. A failure is decided from the first bytes
    that show it; a success once its answer is whole. *)
