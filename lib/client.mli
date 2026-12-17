(** The pool and the client, written once over a {!Httpc.Client.RUNNER}.

    {b The pool.} Connections are kept by scheme, host and port, and by
    proxy, and the proxy's kind ({!config}'s [proxy]): an http request
    through an http:// or https:// proxy takes a connection to the proxy,
    whatever its host. A request
    takes a connection that can take it, or waits for one in its host's
    queue, first come first served. An HTTP/1.1 connection carries one
    request at a time; an HTTP/2 connection, as many as the server allows.
    A new connection opens while the host has fewer than [max_connections]
    (open or opening): over HTTP/1.1, one for each request waiting; over
    HTTP/2, or until the host's protocol is known, one at a time. It serves
    the first request in the queue, which may not be the one that asked
    for it. A connection closes once idle for [idle_timeout], and leaves
    the pool as soon as the server closes it, or (HTTP/2) sends GOAWAY: the
    requests in progress on it then go on.

    {b Requests.} {!S.send} returns once the response's status and
    headers are known; its body is then read with {!S.Body.next}, which
    keeps the connection until the body's end. The wait for a connection
    is not counted in the request's timeouts, but in [queue_timeout]; the
    wait for the response's head counts in [response_timeout], and the
    wait for the body's bytes in [read_timeout] ({!Httpc.Client.config}). A request that is cancelled
    (Lwt's [Lwt.cancel], Eio's cancellation of its fiber, Async's
    [Httpc_async.with_interrupt]) gives back its
    place in the queue, or ends the request if it was in progress, which
    closes an HTTP/1.1 connection and resets an HTTP/2 stream.

    {b Errors.} An error says whether a byte of the request was written
    ([sent]), and whether the connection had carried a request before
    ([reused]). A request that was not sent can be sent again whatever its
    method.

    {b What is sent.} A request goes out as it is given, so that it can be
    signed before it is sent, as AWS's SigV4 signs a request:

    - The path and the query are sent unchanged: [./] and [../] stay,
      percent-escapes are neither decoded nor added, and the parameters
      keep their order. Only the fragment, after [#], is left out. Through
      an http:// proxy, an http request names its whole URL, as proxies
      expect.
    - [Host] is the request's own, if it has one; otherwise the URL's host
      and port as written: [http://example.com:80/] gives
      [Host: example.com:80]. Over HTTP/2, [:authority] takes the same
      value.
    - The headers keep their order, the case of their names and their
      values, and a header given twice is sent twice. Over HTTP/2, names go
      in lowercase, as HTTP/2 requires, and the headers that HTTP/2 does
      not allow are left out: [Connection], [Keep-Alive],
      [Proxy-Connection], [Transfer-Encoding], [Upgrade], and [TE] unless
      it is [trailers].
    - httpc adds three headers, no more: [Host], when the request has
      none; [Content-Length] from the body, or [Transfer-Encoding: chunked]
      over HTTP/1.1 for a stream of unknown length, in place of the
      request's own; and [Accept-Encoding: gzip] with [decompress], when
      the request asks for no encoding itself.
    - The body is sent as it is. A stream with a length goes with that
      [Content-Length]: a body that the caller frames itself, as AWS's
      [aws-chunked] does, goes unchanged.

    httpc follows no redirect, and sends a request a second time in one case
    only, at once: when the server did not process it (HTTP/2's refused
    streams), or when a connection that had carried requests closes before
    any byte of the response, as servers close idle connections, and the
    request may be sent twice or was not sent. A streamed body is not sent
    again. Over HTTP/1.1, the second time goes on a connection that has
    carried no request. *)

(** {1 Runners} *)

exception Handshake_refused of string
(** With TLS 1.3, the client's side of the handshake ends before the
    server has checked the client's certificate, which it may refuse, or
    want and not get. Its alert then comes in place of the first bytes
    that the client reads, and a request may have been written: the
    server did not process it. A runner's TLS ({!RUNNER.start_tls}) fails
    that read with this exception, and a message, when it is an alert
    about the handshake ({!Connection.handshake_alert}) before any data,
    over TLS 1.3; the request then fails with [`Connect], not sent. *)

(** What a driver gives the client: its concurrency, its clock, its sockets
    and, optionally, its TLS. The drivers implement it; a runner of one's
    own is possible, but this signature may gain functions in any 0.x
    version. *)
module type RUNNER = sig
  type 'a io

  val return : 'a -> 'a io
  val bind : 'a io -> ('a -> 'b io) -> 'b io
  val fail : exn -> 'a io
  val catch : (unit -> 'a io) -> (exn -> 'a io) -> 'a io

  val wait : (('a -> unit) -> unit -> unit) -> 'a io
  (** [wait register]: [register k] arranges for [k v] to be called once,
      from the runner's own thread of control, and returns a function that
      undoes that; [v] is the result. If the waiting is cancelled before
      [k] is called, the function returned is called. Once [k] has been
      called, [wait] must return [v], even if it was cancelled meanwhile:
      [v] may be a place on a connection, which would otherwise be lost. *)

  val now : unit -> float
  (** Seconds, for timeouts, from a monotonic clock: only differences
      count, and setting the system's clock must not change them. *)

  val yield : unit -> unit io
  (** Lets the other tasks that are ready run, before this one goes on. A
      connection's reading calls it after a read that handed a caller its
      response, or a chunk of a body as a slice of the bytes read (HTTP/2),
      so that the caller takes it before more is read: the next chunk then
      goes to the caller where it was read too, rather than being copied to
      wait. *)

  type scope
  (** What owns the background tasks and the sockets: an Eio switch; nothing
      for Lwt and Async. *)

  val spawn : scope -> (unit -> unit io) -> unit
  (** Runs in the background. It must not fail. *)

  val timer : scope -> float -> (unit -> unit) -> unit -> unit
  (** [timer s d f] calls [f] in [d] seconds; the result cancels it. *)

  type socket

  val connect :
    scope ->
    host:string ->
    port:int ->
    local_only:bool ->
    on_cancel:((unit -> unit) -> unit) ->
    socket io
  (** A TCP connection; fails with [Failure] and a message. With
      [local_only], only to the host's local addresses
      ({!Httpc.Happy_eyeballs.is_local}): it fails with
      {!Httpc.Happy_eyeballs.refused_message} if the host has no other. The
      drivers resolve and connect with
      {!Httpc.Happy_eyeballs.Make.connect_host}.

      It calls [on_cancel] with a function that stops it, which the client
      calls at the connect timeout: the attempts end, their sockets close,
      and [connect] fails with [Failure]. A socket connected all the same
      may still be given, and the client closes it. *)

  val resolve : scope -> string -> Ipaddr.t list io
  (** [resolve scope name]: the addresses of a host's name, IPv6 ones
      first, then IPv4 ones, each family in the resolver's order; [[]] if
      it has none, or fails with [Failure] and a message. The client asks
      for them for a SOCKS5 proxy ([socks5://]), which it gives the first
      address. *)

  val start_tls :
    scope ->
    socket ->
    host:string ->
    port:int ->
    alpn:string list ->
    (socket * string option) io
  (** [start_tls scope socket ~host ~port ~alpn]: TLS by the runner itself,
      such as OpenSSL, for [Runner_tls], on a socket from {!connect}, to
      [host] and [port], directly or through a proxy's tunnel; or to an
      https:// proxy, [host] and [port] being the proxy's, with ALPN
      [http/1.1]. The socket
      of the result reads and writes plain bytes; closing it closes
      [socket] too. The result also gives the protocol that ALPN chose, if
      any. The server's certificate is checked against [host]. On failure,
      with [Failure] and a message, [socket] is closed. A runner without
      its own TLS fails. *)

  val read : socket -> Bigstringaf.t -> off:int -> len:int -> int io
  (** At most [len] bytes; [0] at the end of the input. Fails with
      [Failure] and a message, or with {!Httpc.Client.Handshake_refused} for a socket
      secured by {!start_tls}, when the server refused the TLS 1.3
      handshake that [start_tls] had seen end. *)

  val write : socket -> string list -> unit io

  val write_last : socket -> string list -> unit io
  (** The last bytes of a connection that httpc closes, a few dozen: TLS's
      close_notify, after an HTTP/2 GOAWAY frame if any. A runner that
      cancels its background tasks when their scope ends, as Eio does,
      lets this write finish, within a short time, so that the server sees
      the connection end properly. Others write as {!val-write} does. *)

  val close : socket -> unit
end

(** {1 Requests} *)

type meth =
  [ `GET
  | `HEAD
  | `POST
  | `PUT
  | `DELETE
  | `PATCH
  | `OPTIONS
  | `TRACE
  | `Other of string ]
(** A request's method. [`Other] is for the others, such as WebDAV's: in
    uppercase, since methods are case-sensitive and "get" is not GET.
    [`Other "CONNECT"] fails: CONNECT asks a proxy for a tunnel, which
    httpc opens itself. *)

val meth_to_string : meth -> string

val meth_of_string : string -> meth
(** A constructor for the eight methods, in uppercase, or [`Other]. *)

(** {1 Configuration} *)

(** How https connections are secured. *)
type tls =
  | Ocaml_tls of X509.Authenticator.t
      (** ocaml-tls, inside the connection: the runner moves encrypted
          bytes. The authenticator checks server certificates, and httpc
          refuses RSA keys under 2048 bits in their chain, and finite-field
          Diffie-Hellman before TLS 1.3, where the server chooses the group,
          as OpenSSL does at its security level 2. A new
          connection resumes a TLS 1.3 session with a ticket from an earlier
          one to the same host, when the server gives tickets. *)
  | Runner_tls
      (** The runner's own TLS ({!RUNNER.start_tls}), such as OpenSSL. *)
  | No_tls  (** https URLs fail. *)

type certificate = {
  chain : X509.Certificate.t list;
      (** The client's certificate first, then the intermediate
          certificates, if any, each signed by the next. *)
  key : X509.Private_key.t;  (** The private key of the first. *)
}
(** A client certificate, for TLS client authentication ("mutual TLS"):
    what the client shows to a server that asks for one, given to the
    client when it is made ({!S.create}). Without one, a server that asks
    gets none. It goes to every https host of the client that asks, so a
    certificate meant for one service needs a client of its own; a
    client's connections, its pool and its TLS sessions all have the same
    one. With [Runner_tls], the OpenSSL drivers load it into the context
    they make ([Httpc_eio_ssl.create], [Httpc_lwt_ssl.create]); a context
    of one's own has its own certificate, if any.

    A server that refuses the certificate, or wants one and gets none,
    fails the request with [`Connect], not sent. With TLS 1.3, the
    client's side of the handshake ends before the server checks the
    certificate, and a request may go: the server's refusal then comes as
    an alert in place of the response, which fails the request in the same
    way ({!Httpc.Client.Handshake_refused}). A certificate that ocaml-tls
    does not take (see {!certificate_of_pem}) fails the requests with
    [`Connect], before any connection. *)

val certificate_of_pem :
  chain:string -> key:string -> (certificate, [ `Msg of string ]) result
(** [certificate_of_pem ~chain ~key] reads a certificate chain and its
    private key in PEM, and checks them as ocaml-tls does: that the key is
    the certificate's, that an RSA key has at least 1024 bits, and that
    each certificate of the chain is signed by the next. The key is an
    unencrypted [PRIVATE KEY] (PKCS #8), [RSA PRIVATE KEY] or
    [EC PRIVATE KEY]: x509 does not read encrypted PEM keys. A PKCS #12
    file, which has a password, can be read with x509 ([X509.PKCS12]) to
    make the record. Error messages do not quote the key. *)

val certificate_of_files :
  chain:string -> key:string -> (certificate, [ `Msg of string ]) result
(** The same from files, as libcurl's [CURLOPT_SSLCERT] and
    [CURLOPT_SSLKEY] take them. Both may name one file holding the
    certificates and the key. *)

(** Where the proxies come from: see {!Proxy.config}. *)
type cleartext =
  | Cleartext_anywhere  (** http URLs reach any host, as with libcurl. *)
  | Cleartext_local
      (** http URLs reach only this machine and those on its link: the
          host's addresses must be loopback or link-local ones
          ({!Httpc.Happy_eyeballs.is_local}), the others are left out. Through a
          proxy, the proxy must be local too, but an https:// one, to which
          the bytes go encrypted; and the host must be [localhost] or such
          an address, written as one ({!Happy_eyeballs.is_local_name}),
          since the proxy resolves its name; through a socks5:// proxy, the
          client resolves it, and the address it gives the proxy must be
          local. The default. *)
  | No_cleartext  (** http URLs fail. *)

type proxy = Proxy.config =
  | From_env
      (** From the environment, as libcurl reads it: [http_proxy] for http
          URLs (lowercase only: [HTTP_PROXY] may come from a request's
          [Proxy] header in a CGI program), [https_proxy] or [HTTPS_PROXY]
          for https URLs, else [all_proxy] or [ALL_PROXY]; and [no_proxy]
          or [NO_PROXY], the hosts to reach directly ({!Proxy.no_proxy}).
          The lowercase name comes first; an empty variable counts as
          unset. The environment is read once, by {!S.create}. *)
  | No_proxy  (** Every request goes directly. *)
  | Proxy of { url : string; no_proxy : string }
      (** Every request goes through the proxy at [url]
          ({!Proxy.of_url}), but those to the hosts in [no_proxy], a list
          as [NO_PROXY]'s. The environment is not read. *)

type config = {
  max_connections : int;
      (** Per host: open, or opening. A connection that left the pool (after
          GOAWAY, or past its lifetime) does not count while its last
          requests end. *)
  idle_timeout : float;
      (** Seconds an idle HTTP/1.1 connection stays open: less than a load
          balancer's, which may drop it without a word, and less than
          servers commonly keep it, since a server that closes it just as a
          request goes leaves the request's fate unknown. A server that
          gives its own ([Keep-Alive: timeout=N]) gets a second less than
          it, if that is shorter. A request goes to the connection used
          last, so that the others close when not needed. *)
  http2_idle_timeout : float;
      (** Seconds an idle HTTP/2 connection stays open. It may be longer
          than [idle_timeout]: an HTTP/2 server that closes a connection
          says which requests it did not process (GOAWAY), and those are
          sent again. *)
  http2_idle_ping : float;
      (** Seconds after which an idle HTTP/2 connection gets a PING; then
          every [http2_idle_ping_interval] seconds while it stays idle. A
          connection that a NAT or a load balancer dropped without a word
          fails when no answer comes within [ping_timeout], rather than
          with the next request; and the PING keeps such a middlebox from
          dropping it. A request waits for the answer of a PING in
          progress. [infinity] sends none. *)
  http2_idle_ping_interval : float;
      (** The defaults, 20 and 30 seconds, send three PINGs in 90 seconds
          of idleness: gRPC's servers (grpc-go) close a connection that
          sends a fourth without a response in between. *)
  http2_busy_ping : float;
      (** Seconds without a byte from the server, while an HTTP/2
          connection has requests in progress, after which it gets a PING,
          as gRPC's keepalive sends: a connection whose server is gone
          then fails, with its requests, when no answer comes within
          [ping_timeout], rather than when TCP gives up, which may take
          many minutes. Long streams that may stay quiet, such as gRPC's,
          need it. The connection takes no new request until the answer.
          Values under 10 seconds are taken as 10, as grpc-go's clients
          do. [infinity] by default: none. Servers limit how often a
          client may send PINGs: by default, grpc-go's servers close with
          GOAWAY ([ENHANCE_YOUR_CALM], "too_many_pings") a connection that
          keeps sending them more often than every 5 minutes while the
          server sends nothing. *)
  connect_timeout : float;  (** Seconds for TCP, a proxy's tunnel, and TLS. *)
  http2 : bool;
      (** Whether https connections offer HTTP/2, through ALPN. The server
          chooses: HTTP/2 or HTTP/1.1. http URLs use HTTP/1.1. *)
  ping_timeout : float;
      (** After a request's timeout on an HTTP/2 connection, which carries
          other requests, or its cancellation before the response, the
          client sends a PING, and gives the connection no request until
          the answer: requests wait for it, for up to [ping_timeout]
          seconds, before their own timeouts start. Without an answer
          within [ping_timeout] seconds, the server is taken as gone: the
          connection fails, with its requests in progress, and the next
          requests go to a new one. The same for the PINGs sent to idle
          connections ([http2_idle_ping]), and to busy ones
          ([http2_busy_ping]). A connection has one PING at a time waiting
          for its answer. *)
  max_lifetime : float;
      (** Seconds a connection is used for, give or take 10%: then it
          takes no more requests, and closes once its requests are done.
          A busy connection, which never goes idle, thus follows the
          server's changes too: its address, its machines. *)
  non_idempotent_reuse : float;
      (** A request that may not be sent twice reuses an HTTP/1.1
          connection only if it was used in the last [non_idempotent_reuse]
          seconds: a server may close a connection idle for longer just as
          the request goes, and then whether it performed the request is
          not known. Otherwise the request gets a new connection. 0 gives
          such requests a new connection each. *)
  queue_timeout : float;
      (** Seconds a request may wait for a place on a connection: then it
          fails with [`Timeout], not sent. A request waits when the host
          has [max_connections] busy, or when an HTTP/2 server allows no
          more streams, maybe none at all. [infinity] by default: no
          limit. *)
  response_timeout : float;
      (** Seconds a request may go without progress before its response's
          head: then it fails with [`Timeout]. The wait starts when the
          request has a connection, and starts again each time a piece of
          its body is written to the socket, so that a long upload is not
          cut, but one that the server stops reading is. Once the body is
          written, it is the time the server takes to answer. [60.] by
          default; a server that may think for longer before answering,
          such as a language model's, needs more, and [infinity] turns the
          limit off. {!S.send} may give its own. *)
  read_timeout : float;
      (** Seconds that {!S.Body.next} may wait without a byte: then the
          body fails with [`Timeout], and the request ends, as with
          {!S.Body.abort}. Only the time the caller waits counts. [60.] by
          default; a stream of events that may be quiet for longer, such as
          server-sent events, needs more, or [infinity] for no limit.
          {!S.send} may give its own. *)
  fail_fast : float;
      (** Seconds during which, once a connection to a host failed to open,
          new requests to that host fail at once with the same error,
          rather than each wait for its own [connect_timeout]. A connection
          that opens ends it. Requests already waiting are not affected.
          [0.] by default: off. *)
  decompress : bool;
      (** Whether requests ask for gzip ([Accept-Encoding: gzip]), and
          decompress the bodies that come with it. [false] by default.
          {!S.send} may say otherwise for a request. A request does not ask
          when its headers have an [Accept-Encoding] (the caller then gets
          the body as the server encoded it), or a [Range], or when its
          method is HEAD.

          A response whose [Content-Encoding] is [gzip] (or [x-gzip]), and
          nothing else, is decompressed as its body is read, and its
          headers lose [Content-Encoding] and [Content-Length], which
          describe the compressed body. A response with other codings, such
          as [br], or [gzip, gzip], comes as it is, with its headers, as do
          204 and 304. The body may hold several gzip members, one after the
          other, as RFC 1952 allows; anything else after them, a truncated
          member, or a CRC-32 that does not match, fails the body with
          [`Decompression]. An empty body stays empty. *)
  max_decompressed : int;
      (** The most bytes that a decompressed body may give: past them, the
          body fails with [`Too_large], and the request ends, as with
          {!S.Body.abort}. deflate can compress a run of bytes about a
          thousand times: a megabyte of gzip can decompress to a gigabyte.
          64 MiB by default, for every request: a larger download needs a
          client with a larger limit. Bodies that are not decompressed
          have no limit; {!S.Body.to_string} may give one. Neither limit
          stops a body that gives nothing, such as gzip data with an
          endless file name: the caller's timeout or cancellation does. *)
  proxy : proxy;
      (** The proxy that requests go through, if any. [From_env] by
          default, as libcurl. httpc supports http://, https://, socks5://
          and socks5h:// proxies ({!Proxy.of_url}); another kind, such as
          socks4://, fails the requests that would go through it
          ([`Connect], not sent).

          Through an http:// or https:// proxy, an http request goes to
          the proxy, in absolute form ([GET http://host/path]); the
          connections to a proxy carry the requests of every host, and
          [max_connections] is the proxy's. An https request goes through
          a tunnel that the proxy opens (CONNECT), then TLS with the host,
          and ALPN's choice of HTTP/1.1 or HTTP/2: the tunnels are the
          host's connections. A proxy that refuses the tunnel, with a
          status other than 2xx, fails the request ([`Connect], not sent),
          with the status but not the body. The proxy's URL may give a user
          and a password: they go to the proxy as [Proxy-Authorization:
          Basic], with each http request or with the CONNECT request, never
          to the host; error messages do not give them.

          To an https:// proxy, the client speaks TLS first, and checks the
          proxy's certificate as a server's, with [tls], for the proxy's
          name; ALPN offers [http/1.1] only, and the client's [certificate]
          is not sent (with OpenSSL, the driver's context serves the proxy
          too, a certificate in it included). An https request then runs
          TLS with the host inside that TLS, which needs [Ocaml_tls]: with
          [Runner_tls], such a request fails ([`Connect], not sent), while
          http and ws requests go through. [No_tls] fails every request
          through an https:// proxy.

          Through a SOCKS5 proxy (RFC 1928), every request, http or https,
          goes through a tunnel to its host, which is the host's
          connection, as with CONNECT; then TLS with the host for https.
          With socks5://, the client resolves the host's name
          ({!RUNNER.resolve}) and gives the proxy its first address; with
          socks5h://, the proxy resolves it. The URL's user and password,
          if any, go to the proxy as RFC 1929 says. A refusal fails the
          request ([`Connect], not sent), with the reply's code.

          The connect timeout covers the proxy's TLS and tunnel too. *)
  cleartext : cleartext;
      (** Which hosts http URLs (and ws URLs) may reach, in cleartext:
          [Cleartext_local] by default, only this machine and those on its
          link, such as a cloud's metadata server
          ([http://metadata.google.internal]); so that a URL written
          [http://] by mistake does not send credentials over the network
          in the clear. A request refused fails with [`Connect], not sent.
          An https request through a proxy is not affected: it goes through
          it encrypted, in a tunnel. *)
  sensitive_headers : string list;
      (** HTTP/2 compresses headers (HPACK): a value sent again is sent as
          a reference to the first. An attacker who can add text to the
          requests and watch their size could find a secret that way, a
          byte at a time (CRIME). A header whose name, in lowercase,
          contains one of these strings is never indexed, and always sent
          in full: by default, ["authorization"], ["cookie"], ["key"],
          ["token"], ["secret"], ["password"] and ["session"], which take
          in [Proxy-Authorization], [X-Api-Key] or
          [X-Shopify-Access-Token]. *)
}

val default_config : config
(** 8 connections per host, idle for at most 30 seconds (90 over HTTP/2),
    20 seconds to connect, HTTP/2 offered, no decompression, no PINGs
    while busy, proxies from the environment. A configuration of one's own
    starts from it: [{ default_config with max_connections = 4 }]. New
    fields may come in later versions. *)

(** {1 Errors} *)

type error = {
  sent : bool;
      (** Whether a byte of the request was written, and the server did not
          refuse it: when [false], the server did not process it. Over
          HTTP/2, it may be [true] for a request whose bytes had not
          left. *)
  reused : bool;  (** The connection had carried a request before. *)
  reason :
    [ `Url of string
      (** The URL cannot be used: not http or https, or with characters
          that a URL does not allow, such as spaces or line breaks, which
          go percent-encoded. *)
    | `Invalid_request of string
      (** The method, or a header's name or value, has characters that
          HTTP does not allow, such as line breaks: written as they are,
          they would change the request. Or the method is CONNECT, which
          asks a proxy for a tunnel: httpc opens its own ({!config}'s
          [proxy]). *)
    | `Connect of string
      (** TCP or TLS failed, or the proxy: it cannot be used, it cannot be
          reached, or it did not open the tunnel. *)
    | `Timeout
    | `Closed_before_response
      (** The connection closed before any byte of the response. *)
    | `Malformed_response of string
    | `Failed of string
      (** The connection failed after it was opened, or (HTTP/2) the
          request's stream. *)
    | `Refused
      (** HTTP/2: the server did not process the request, which can be
          sent again (REFUSED_STREAM, or GOAWAY before its stream). *)
    | `Body of string  (** The request's body failed. *)
    | `Decompression of string
      (** The response's body is not valid gzip data, or ends inside a gzip
          member ([decompress]). *)
    | `Too_large of int
      (** The response's body is larger than the limit, in bytes: that of
          a decompressed body ([max_decompressed]), or that of
          {!S.Body.to_string}. *)
    ];
}
(** Why a request failed. [reason] may gain cases in later versions: a
    match on it keeps a case for the others. *)

val error_to_string : error -> string

(** {1 Counters} *)

type stats = {
  opened : int;  (** Connections opened, or tried. *)
  connect_failures : int;
      (** Connections that failed before they could carry a request: TCP,
          TLS, or [connect_timeout]. *)
  failures : int;
      (** Connections that failed later, while the client still used them:
          the server broke the protocol or sent a GOAWAY with an error, a
          read or a write failed, or a PING got no answer. A server that
          closes an idle HTTP/1.1 connection does not count, nor does a
          connection that the client closed, after a timeout for
          instance. *)
  retired : int;  (** Connections that left the pool past [max_lifetime]. *)
  goaways : int;
      (** HTTP/2 connections that left after a GOAWAY without an error. *)
  requests : int;
      (** Requests given to a connection, each sending counted, the second
          one too. *)
  reused : int;
      (** Of those, the ones on a connection that had carried a request
          before. *)
  sent_again : int;
      (** Requests sent a second time, at once: refused by an HTTP/2
          server, or on a reused connection that closed before any byte of
          the response. *)
  unanswered_pings : int;
      (** HTTP/2 connections given up because a PING, sent after a
          timeout, a cancellation, while idle or while busy, got no answer
          within [ping_timeout]. *)
  idle_pings : int;  (** PINGs sent to idle HTTP/2 connections. *)
  busy_pings : int;
      (** PINGs sent to HTTP/2 connections with requests in progress
          ([http2_busy_ping]). *)
}

(** {1 The client} *)

module type S = sig
  type 'a io
  type scope

  type t
  (** A pool and its configuration, shared by any number of requests. A
      client is not safe to use from several domains: each domain makes its
      own. *)

  val create :
    tls:tls -> ?certificate:certificate -> ?config:config -> scope -> t
  (** A client whose https connections are secured by [tls], with the
      client certificate [certificate], if any. The drivers give their
      own TLS by default. *)

  (** A request's body. *)
  type body =
    | Empty
    | String of string
    | Stream of { length : int64 option; next : unit -> string option io }
        (** [next] gives the chunks, then [None]. Without [length], the body
            is sent chunked. *)

  type request = {
    meth : meth;
    url : string;  (** Absolute: http or https. *)
    headers : (string * string) list;
        (** Sent as they are, with [Host], [Content-Length] or
            [Transfer-Encoding] added (see "What is sent" above): no
            [Content-Length] for an empty body with GET, HEAD, DELETE,
            OPTIONS or TRACE, whose meaning does not anticipate one. *)
    body : body;
  }

  module Body : sig
    type t
    (** A response's body, as it arrives. *)

    val next : t -> (string option, error) result io
    (** The next chunk, or [None] at its end. The connection waits while
        no chunk is asked for. Each chunk is a new string: {!next_slice}
        avoids that copy, which counts for a large body. *)

    type slice = { buf : Bigstringaf.t; off : int; len : int }
    (** [len] bytes of [buf], from [off]. *)

    val next_slice : t -> (slice option, error) result io
    (** As {!next}, without copying the chunk: the slice is valid until the
        next call on this body ({!next}, {!next_slice}, {!abort} or
        {!to_string}). A decompressed body gives slices of at most 16 KiB. *)

    val abort : t -> unit
    (** Stops at once: over HTTP/1.1, that closes the connection; over
        HTTP/2, it resets the request's stream, and the connection goes
        on. Nothing happens to a body already read to its end. *)

    val to_string : ?max:int -> t -> (string, error) result io
    (** The rest of the body. With [max], a body longer than [max] bytes
        fails with [`Too_large], and the request ends, as with {!abort}:
        a runner that keeps an error's body, for instance, need not keep
        all that a server sends. *)

    val trailers : t -> (string * string) list
    (** The response's trailers: header fields that the server sends after
        the body, such as gRPC's [grpc-status]. They are known once
        {!next}, {!next_slice} or {!to_string} has given the body's end;
        before that, and after an error or {!abort}, this is [[]], as it
        is for a response without trailers.

        Over HTTP/1.1, they are the trailer section of a chunked body. A
        request says that it takes trailers with [TE: trailers], which
        gRPC's servers ask for, and which httpc passes on over HTTP/2;
        over HTTP/1.1, [TE] goes as given.

        Trailers are checked as the response's headers are: a
        pseudo-header (RFC 9113 §8.1), a name or a value that a header may
        not have, or a block of trailers larger than a response's head may
        be (256 KiB; over HTTP/1.1, a trailer section larger than 64 KiB),
        fails the body with [`Malformed_response]. Over HTTP/1.1, the
        connection then closes. *)
  end

  type response = {
    status : int;
    headers : (string * string) list;
    body : Body.t;
  }

  val send :
    t ->
    ?timeout:float ->
    ?response_timeout:float ->
    ?read_timeout:float ->
    ?idempotent:bool ->
    ?decompress:bool ->
    request ->
    (response, error) result io
  (** [send t r] sends [r], and returns once the status and the headers of
      its response are known. [timeout], in seconds, counts from the moment
      [r] has a connection to the end of its response's headers. The body
      must be read to its end, or aborted, to free the connection.
      [response_timeout] and [read_timeout] replace the configuration's for
      this request.

      With an [Expect: 100-continue] header and a body, over HTTP/1.1, the
      body waits for the server's [100 Continue], for a second at most. A
      response that comes first, such as 401 or 413, means that the body is
      not sent, and the connection closes after the response. Over HTTP/2,
      the body goes at once.

      [idempotent] says whether [r] may be sent twice; by default, whether
      its method is GET, HEAD, PUT, DELETE, OPTIONS or TRACE. A request that
      may not goes on an HTTP/1.1 connection only if it was used in the
      last [non_idempotent_reuse] seconds, or else on a new one
      ({!Httpc.Client.config}).

      [decompress] replaces the configuration's for this request: whether
      it asks for gzip, and decompresses the body ({!Httpc.Client.config}).

      {!with_response} frees the connection itself. It is also the safe
      way to race requests: a response that comes as its request is
      cancelled may still be returned, and a combinator such as [Lwt.pick]
      or [Eio.Fiber.first] then drops it, with a body that nobody reads. *)

  val with_response :
    t ->
    ?timeout:float ->
    ?response_timeout:float ->
    ?read_timeout:float ->
    ?idempotent:bool ->
    ?decompress:bool ->
    request ->
    (response -> 'a io) ->
    ('a, error) result io
  (** [with_response t r f] sends [r] as {!send} does, and gives its
      response to [f]. When [f] returns, raises, or is cancelled, a body
      that [f] has not read to its end is aborted ({!Body.abort}), so that
      no connection waits for a reader that has gone. The body cannot be
      read after [f].

      A body read to its end, with {!Body.to_string}, or with {!Body.next}
      until it gives [None], leaves its connection in the pool. One left
      unread closes an HTTP/1.1 connection, and resets an HTTP/2 stream. *)

  (** A connection handed over after [101 Switching Protocols]: the bytes
      of the new protocol, both ways, as they are. The connection is the
      caller's, out of the pool, until {!close}. *)
  module Upgraded : sig
    type t

    val headers : t -> (string * string) list
    (** The headers of the 101. A WebSocket client checks
        [Sec-WebSocket-Accept] here. *)

    val read : t -> (string option, error) result io
    (** The next bytes from the server, starting with those that came
        right after the 101, or [None] once it has closed the connection.
        The connection waits while no read is asked for. There is no
        timeout, not even [read_timeout]: a session may be quiet for long,
        and the protocol's own PINGs, if it has any, tell a server gone
        silent. A read cancelled leaves the connection open: the bytes it
        was waiting for go to the next read. *)

    val read_slice : t -> (Body.slice option, error) result io
    (** As {!val-read}, without a copy, as {!Body.next_slice}. *)

    val write : t -> string -> (unit, error) result io
    (** Sends bytes, and returns once they are handed to the socket. Writes
        go in the order they are made, from any number of fibers, and
        alongside a read in progress. *)

    val close : t -> unit
    (** Closes the connection at once: what was written and not sent yet is
        sent first. Over TLS, a [close_notify] goes last. *)
  end

  val upgrade :
    t ->
    ?timeout:float ->
    ?response_timeout:float ->
    ?read_timeout:float ->
    protocol:string ->
    request ->
    ([ `Upgraded of Upgraded.t | `Response of response ], error) result io
  (** [upgrade t ~protocol r] asks the server to switch the connection to
      [protocol] ([Upgrade], RFC 9110 §7.8), for a WebSocket for instance:
      [protocol] is ["websocket"], and [r] carries the
      [Sec-WebSocket-Key] and [Sec-WebSocket-Version] headers. The
      [Connection] and [Upgrade] headers are httpc's. [r]'s URL may be ws
      or wss, which are http and https here, and [r] has no body.

      The request goes over HTTP/1.1, on the connections kept for such
      requests, apart from the others. One that switches leaves the pool:
      a long session takes no place from requests, nor from other
      upgrades. Through a proxy, it goes through a tunnel
      (CONNECT), in clear too, as RFC 6455 §4.1 says: a proxy that
      forwards requests would not pass the switch on. Timeouts are those
      of {!send}, up to the 101.

      [`Upgraded] when the server switched to [protocol]; a 101 that
      names another protocol, or none, fails with [`Malformed_response].
      [`Response] when it answered otherwise, such as 401: an ordinary
      response, whose body is read as {!send}'s, and [read_timeout] is
      for that body only. *)

  val connections : t -> int
  (** Connections open or opening, all hosts together. *)

  val opened : t -> int
  (** Connections opened so far: [(stats t).opened]. *)

  val stats : t -> stats
  (** What happened so far, all hosts together. *)

  val close : t -> unit
  (** Closes the idle connections, and those that become idle. It returns
      at once: requests in progress go on, and their connections close
      when they end. Nothing waits for them; with Eio, the switch's end
      closes them all. *)
end

module Make (R : RUNNER) : S with type 'a io = 'a R.io and type scope = R.scope
