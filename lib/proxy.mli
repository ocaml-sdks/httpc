(** Proxies: which one a request goes through, as libcurl reads them from
    the environment, and the bytes of a CONNECT exchange. The client
    ({!Client}) uses them; they do no I/O.

    Only http:// proxies are supported: the client speaks to them in
    clear. *)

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

type t = private {
  host : string;  (** Without the brackets of an IPv6 address. *)
  port : int;
  authorization : string option;
      (** The value of [Proxy-Authorization], from the URL's user and
          password: [Basic], sent without waiting for a 407. *)
  key : string;  (** The host, the port and the credentials, for a pool. *)
}
(** An http:// proxy. *)

val of_url : string -> (t, string) result
(** [of_url url]: the proxy at [url], [[http://][user[:password]@]host[:port]],
    where the user and the password are percent-encoded, and the port is
    1080 by default, as with libcurl. What follows the host and the port is
    ignored. A scheme other than http, such as https or socks5, is an
    error. The messages do not quote the URL, which may hold a password. *)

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
  | `Established  (** A 2xx: the tunnel is open. *)
  | `Refused of int  (** Another status; what follows its head is not read. *)
  | `Malformed of string
    (** Not an HTTP/1 status line, a head larger than {!max_head}, or bytes
        after a 2xx's head, which can only come once the client has started
        its TLS handshake. *)
  ]
(** Adds bytes from the proxy. A 2xx's [Content-Length] and
    [Transfer-Encoding] are ignored, as RFC 9110 asks: the tunnel starts
    after its head. *)
