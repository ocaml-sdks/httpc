(** Requests, responses, configuration and errors, shared by every driver.

    You make requests through a driver: [Httpc_eio], [Httpc_lwt] or
    [Httpc_async], or [Httpc_eio_ssl] and [Httpc_lwt_ssl] for OpenSSL. Each
    driver includes the signature {!S}, documented here, and adds a
    [create] of its own.

    {1:pool Connections}

    The client keeps a pool of connections for each scheme, host and port,
    and for each proxy. Through an http:// or https:// proxy, the http
    requests to every host share the connections to that proxy.

    A request uses a free connection if there is one. Otherwise it waits
    in its host's queue, first come first served. An HTTP/1.1 connection
    carries one request at a time, and an HTTP/2 connection carries as
    many as the server allows.

    While a host has fewer than [max_connections] connections, open or
    opening, the client opens new ones. Over HTTP/1.1, it opens one for
    each waiting request. Over HTTP/2, or before it knows which version
    the host speaks, it opens one at a time. A new connection serves the
    first request in the queue, which may not be the request that caused
    it to open.

    A connection closes after [idle_timeout] without use. It leaves the
    pool as soon as the server closes it, or as soon as an HTTP/2 server
    says that it will take no new requests (a GOAWAY frame). The requests
    already in progress on it carry on.

    {1:requests Requests and timeouts}

    {!S.with_response} sends a request and gives its response to a
    function, once the status and the headers have arrived. The function
    reads the body, and the connection is freed when it returns, whatever
    happens. {!S.send} returns the response instead: its body must then be
    read to its end, or aborted, to free the connection.

    Each step of a request has its own limit, in seconds:

    - Waiting for a connection: [queue_timeout], no limit by default.
    - Opening a connection, with TCP, TLS and a proxy's tunnel:
      [connect_timeout].
    - From the moment the request has a connection to the end of the
      response's headers: [response_timeout], the longest time without
      progress, and the request's own [attempt_timeout], if it has one,
      which limits the total.
    - Reading the body: [read_timeout], for each wait for more bytes.

    Three limits cover several steps, from the call: a request's [start_timeout]
    ends when it has a connection, its [headers_timeout] ends when the
    response's headers arrive, and its [total_timeout] also covers reading the
    body. A [`Timeout] error says what the request was doing when its time ran
    out ({!type-phase}), and which limit that was ({!type-limit}).

    [start_timeout], [attempt_timeout], [headers_timeout] and [total_timeout]
    are arguments of the request (see {!S.with_response}). The others are fields
    of {!config}. A request is cancelled the way its driver cancels things: with
    [Lwt.cancel] for Lwt, by cancelling its fiber for Eio, and with
    [Httpc_async.with_interrupt] for Async. A request waiting for a connection
    then leaves the queue. A request in progress ends, which closes an HTTP/1.1
    connection, and resets only its own stream on an HTTP/2 connection.

    {1:retries When a request is sent twice}

    httpc never follows redirects. It sends a request a second time, at
    once, in two cases only:

    - An HTTP/2 server says that it did not process the request.
    - A connection that had already carried requests closes before any
      byte of the response arrives. Servers close connections that they
      consider idle this way. httpc then sends the request again only if
      it may be sent twice (see [idempotent] in {!S.with_response}), or if
      none of it was written.

    A request whose body is a stream is never sent again. Over HTTP/1.1,
    the second attempt uses a connection that has carried no request.

    {1:sent What is sent}

    A request goes out exactly as it is given, so that it can be signed
    before it is sent, as AWS signs its requests (SigV4):

    - The path and the query are sent unchanged. [./] and [../] stay,
      percent-escapes are neither decoded nor added, and the parameters
      keep their order. Only the fragment, after [#], is left out. Through
      an http:// proxy, an http request gives its whole URL, as proxies
      expect.
    - [Host] is the request's own, if it has one. Otherwise it is the URL's
      host and port as written: [http://example.com:80/] gives
      [Host: example.com:80]. Over HTTP/2, [:authority] takes the same
      value.
    - The headers keep their order, the case of their names and their
      values, and a header given twice is sent twice. Over HTTP/2, names
      are sent in lowercase, as HTTP/2 requires, and the headers that
      HTTP/2 does not allow are left out: [Connection], [Keep-Alive],
      [Proxy-Connection], [Transfer-Encoding], [Upgrade], and [TE] unless
      its value is [trailers].
    - The body is sent as it is. A stream with a length is sent with that
      length as its [Content-Length], so a body that the caller encodes
      itself, such as AWS's [aws-chunked] format, arrives as written.

    httpc adds three things, and nothing else:

    - [Host], when the request has none.
    - The body's length. httpc removes any [Content-Length] or
      [Transfer-Encoding] that the request has, and sends a
      [Content-Length] computed from the body. Over HTTP/1.1, a stream
      without a length is sent with [Transfer-Encoding: chunked] instead.
      An empty body has no [Content-Length] with GET, HEAD, DELETE, OPTIONS
      or TRACE, which normally have no body.
    - [Accept-Encoding: gzip], when [decompress] is on, unless the request
      has an [Accept-Encoding] or a [Range] header, or is a HEAD.

    {1:logs Secrets in debug logs}

    httpc writes no logs, but ocaml-tls does, with the [Logs] library. At
    the [Debug] level, its source ["tls.tracing"] writes everything that TLS
    protects: requests and responses with their tokens, passwords and bodies,
    and secrets of the TLS connection itself. A program that turns on [Debug]
    for every source, with [Logs.set_level], would write them too.

    So httpc puts this source back to the [Info] level before it uses
    ocaml-tls, each time. This is for the whole program: its other uses of
    ocaml-tls do not write these messages either, except between a call to
    [Logs.set_level] and the next time that httpc uses ocaml-tls. To see them,
    set [tls_tracing] in {!config}, for all the clients and the servers of the
    program: one without it turns them off for all. *)

(** {1 Methods} *)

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
(** A request's method, the same type as {!Navette_kit.Method.t}.
    [`Other] is for any other method, such as WebDAV's, in uppercase:
    methods are case-sensitive, and "get" is not GET. [`Other "CONNECT"]
    fails, since httpc opens proxy tunnels itself. *)

val meth_to_string : meth -> string

val meth_of_string : string -> meth
(** The constructor of one of the eight methods above, written in
    uppercase, or [`Other]. *)

(** {1 TLS} *)

(** How https connections are secured. A driver's [create] chooses it. *)
type tls =
  | Ocaml_tls of X509.Authenticator.t
      (** TLS by ocaml-tls. The authenticator checks the servers'
          certificates. [Ca_certs.authenticator ()] returns one that trusts
          the system's CA certificates. Like OpenSSL at its security level
          2, httpc refuses RSA keys under 2048 bits, and before TLS 1.3, key
          exchanges whose parameters the server chooses (finite-field
          Diffie-Hellman). With TLS 1.3, a later connection to the same
          host resumes the TLS session when the server allows it. *)
  | Ocaml_tls_deferred of
      (unit -> (X509.Authenticator.t, [ `Msg of string ]) result)
      (** As [Ocaml_tls], with an authenticator made at the first
          connection that needs TLS, so that a client that never does
          need not read CA certificates. The function is called once. If it
          gives an error, or raises an exception, each connection that needs
          TLS fails with [`Connect] and [sent = false], saying why. It is the
          default of [Httpc_eio], [Httpc_lwt] and [Httpc_async], with the
          system's CA certificates. *)
  | Runner_tls
      (** The driver's own TLS, such as OpenSSL in [Httpc_eio_ssl] and
          [Httpc_lwt_ssl]. *)
  | No_tls  (** No TLS: https URLs fail. *)

type certificate = {
  chain : X509.Certificate.t list;
      (** The client's certificate first, then the intermediate
          certificates, if any, each signed by the next. *)
  key : X509.Private_key.t;  (** The private key of the first. *)
}
(** A client certificate, for servers that ask for one (mutual TLS). A
    client sends it to every https server that asks, so use a separate
    client for each certificate. A driver's [create] takes it.

    With OpenSSL, the drivers load it into the context they make. A
    context that you make yourself carries its own certificate, if any.

    A server that refuses the certificate, or wants one and gets none,
    fails the request with [`Connect], and [sent = false]. A certificate
    that ocaml-tls does not accept (see {!certificate_of_pem}) fails the
    requests the same way, before any connection opens. *)

val certificate_of_pem :
  chain:string -> key:string -> (certificate, [ `Msg of string ]) result
(** [certificate_of_pem ~chain ~key] reads a certificate chain and its
    private key in PEM. It checks them as ocaml-tls does: the key must be
    the certificate's, an RSA key must have at least 1024 bits, and each
    certificate of the chain must be signed by the next. The key is an
    unencrypted [PRIVATE KEY] (PKCS #8), [RSA PRIVATE KEY] or
    [EC PRIVATE KEY], since x509 cannot read encrypted PEM keys. A PKCS #12
    file, which has a password, can be read with x509's [X509.PKCS12] to
    build the record. Error messages never quote the key. *)

val certificate_of_files :
  chain:string -> key:string -> (certificate, [ `Msg of string ]) result
(** The same, from files, as curl's [--cert] and [--key] take them. Both
    may name the same file, holding the certificates and the key. *)

(** {1 Configuration} *)

type protocol =
  [ `Http1  (** HTTP/1.1, for http and https URLs. *)
  | `Http2
    (** HTTP/2 over TLS, for https URLs. The server chooses it through
        ALPN. *)
  | `Http2_cleartext
    (** HTTP/2 without TLS, for http URLs, when [`Http1] is not in the
        list. The client speaks HTTP/2 from the first byte, as gRPC's local
        emulators expect: the server must speak it too. Through an http://
        or https:// proxy, the request goes through a tunnel. *)
  ]
(** A protocol that the client may speak, in the [protocols] field of
    {!config}. This type may gain cases in later versions, such as
    HTTP/3.

    The default, [[`Http1; `Http2]], speaks HTTP/1.1 over http, and over
    https whichever of the two the server prefers. A gRPC client, which
    needs HTTP/2, uses [[`Http2; `Http2_cleartext]]: an https server that
    does not choose HTTP/2 then fails the request with [`Connect], and
    http URLs use HTTP/2 too.

    A request whose scheme none of the protocols carries fails with
    [`Url]; so does {!S.upgrade} without [`Http1]. A {!config} without
    any protocol makes a driver's [create] raise [Invalid_argument]. *)

(** Which hosts http:// and ws:// URLs may reach, since their bytes travel
    unencrypted. It is the [cleartext] field of {!config}. *)
type cleartext =
  | Cleartext_anywhere  (** Any host, as with curl. *)
  | Cleartext_local
      (** Only this machine and the machines on its local network link,
          such as a cloud's metadata server: loopback and link-local
          addresses ({!Httpc.Happy_eyeballs.is_local}). A host's other
          addresses are skipped. This is the default.

          Through a proxy, two more rules apply. The proxy must be local
          too, unless it is an https:// proxy, since the bytes then travel
          encrypted to it. And the host must be written as [localhost] or
          as a local address ({!Httpc.Happy_eyeballs.is_local_name}),
          because the proxy, not httpc, resolves its name. Through a
          socks5:// proxy, httpc resolves the name itself, and checks that
          the address it gives the proxy is local. *)
  | No_cleartext
      (** None: http URLs fail. Unless [cleartext_proxy_password] is set, so
          does every request that would send the password of a proxy
          unencrypted, even to an https URL. *)

(** Where the proxy comes from. It is the [proxy] field of {!config}. *)
type proxy =
  | From_env
      (** From the environment, as curl reads it. http URLs use
          [http_proxy], and https URLs use [https_proxy] or [HTTPS_PROXY].
          Both fall back to [all_proxy] or [ALL_PROXY]. The hosts listed in
          [no_proxy] or [NO_PROXY] are reached directly: names and
          addresses separated by commas, where [example.com] also covers
          its subdomains, and an address may give a number of bits
          ([192.168.0.0/16]). When a name is set in both cases, the
          lowercase one wins, and an empty variable counts as unset.

          Uppercase [HTTP_PROXY] is ignored, because in a CGI program, a
          request's [Proxy] header sets it. The environment is read once,
          when the client is made. *)
  | No_proxy  (** Every request goes directly. *)
  | Proxy of { url : string; no_proxy : string }
      (** Every request goes through the proxy at [url], except those to
          the hosts in [no_proxy], a list in the format of [NO_PROXY]. The
          environment is not read. *)

type decoder_instance = {
  next :
    unit ->
    [ `Output of Bigstringaf.t * int * int | `Await | `End | `Error of string ];
      (** - [`Output (buf, off, len)]: [len] bytes of decompressed data (at least
            one), valid until the next call to [next] or [close];
          - [`Await]: the decoder has used all its input. Call [input] with the
            next piece, or [finish] if there is none;
          - [`End]: the body is complete;
          - [`Error m]: the compressed data is not valid, or is cut short. *)
  input : Bigstringaf.t -> off:int -> len:int -> unit;
      (** Gives the next piece of compressed data, after [`Await]. The bytes
          stay valid until [next] returns [`Await] again. *)
  finish : unit -> unit;  (** Says that the data is complete, after [`Await]. *)
  close : unit -> unit;
      (** Frees the decoder's resources. It may be called several times. *)
}
(** The decompression of one body, piece by piece. *)

type decoder = {
  encoding : string;
      (** The name of the encoding in HTTP headers, such as ["zstd"], in any
          case. It must be a valid HTTP token, other than ["identity"] and
          ["*"]. *)
  create : unit -> decoder_instance;
}
(** A compression format to add to gzip, in {!config.decoders}. [navette-zstd]
    provides one for Zstandard. *)

type config = {
  max_connections : int;
      (** The most connections to one host, open or opening. A connection
          that has left the pool, after a GOAWAY, past its lifetime or
          because its writes fail, no longer counts while its last requests
          finish. *)
  idle_timeout : float;
      (** Seconds an idle HTTP/1.1 connection stays open. Keep it below the
          idle timeouts of load balancers and servers: one that closes the
          connection just as a request goes out leaves you unsure whether
          the request was processed. If a server announces a shorter
          timeout ([Keep-Alive: timeout=N]), the client uses one second
          less than that. Requests go to the connection used most
          recently, so that the ones not needed go idle and close. *)
  http2_idle_timeout : float;
      (** Seconds an idle HTTP/2 connection stays open. It can be longer
          than [idle_timeout]: an HTTP/2 server that closes a connection
          says which requests it did not process, and httpc sends those
          again. *)
  http2_idle_ping : float;
      (** Seconds after which an idle HTTP/2 connection gets a PING, then
          another every [http2_idle_ping_interval] seconds while it stays
          idle. A connection that a NAT or a load balancer dropped silently
          is then found dead when the PING gets no answer within
          [ping_timeout], instead of failing the next request. The PINGs
          also keep such devices from dropping the connection. A request
          waits for the answer to a PING in progress. [infinity] sends
          none. *)
  http2_idle_ping_interval : float;
      (** Seconds between the PINGs that follow the first one, while an
          HTTP/2 connection stays idle. With the defaults, an idle
          connection gets three PINGs in its 90 seconds: gRPC's servers
          (grpc-go) close a connection that sends a fourth without a
          response in between. *)
  http2_busy_ping : float;
      (** Seconds without a byte from the server, while a request of an
          HTTP/2 connection waits for it, after which the client sends a
          PING. A request whose response has begun waits only while the
          program reads its body, or sends the request's: a server is silent
          too when the program reads slowly. If no answer comes within
          [ping_timeout], the server is taken as gone, and the connection
          fails with its requests.
          Otherwise such a connection fails only when TCP gives up, which
          can take many minutes. Long streams that may stay quiet, such as
          gRPC's, need it. The connection takes no new request until the
          answer comes. [infinity], the default, sends none.

          Values under 10 seconds count as 10, as in grpc-go's clients.
          Servers limit how often a client may send PINGs: by default,
          grpc-go's servers close a connection that sends them more often
          than every 5 minutes while the server sends nothing (a GOAWAY
          with [ENHANCE_YOUR_CALM] and "too_many_pings"). *)
  http2_stream_window : int;
      (** How many bytes of a response's body an HTTP/2 server may send before
          the program reads them, from 65535 to 2{^31}-1. Any other value
          makes a driver's [create] raise [Invalid_argument].

          A response can come no faster than this number of bytes for each
          round trip to the server: with a round trip of 100 ms, 4 MiB allows
          about 40 MB/s, and 64 KiB about 0.6 MB/s. But each response that the
          program reads slowly may keep as much in memory, and nothing else
          limits their total for a connection: a lower value suits a program
          that reads many slowly. *)
  connect_timeout : float;
      (** Seconds to open a connection: TCP, a proxy's tunnel, and TLS,
          together. Past it, the requests that wait for the connection fail
          with a [`Timeout] in the phase [`Connect], and [sent = false]. *)
  protocols : protocol list;
      (** The protocols that the client speaks. With https, the server
          chooses among those offered, when the connection opens. *)
  ping_timeout : float;
      (** Seconds to wait for the answer to a PING before taking the server
          as gone. The connection then fails with its requests in progress,
          and later requests go to a new connection. The client sends a
          PING:

          - to an idle HTTP/2 connection ([http2_idle_ping]);
          - to a busy one that has been silent ([http2_busy_ping]);
          - after a request on an HTTP/2 connection times out, or is
            cancelled before its response, if nothing has come from the
            server since the request went, or for as long as the read of a
            body waited.

          Until the answer, the connection takes no new request, and requests
          wait for it, up to [ping_timeout], before their own timeouts start.
          After a request's timeout or cancel, this begins only once the
          server has been silent for a second, and any byte from it ends it:
          a cancel does not delay the next requests. Those sent in that
          second fail with the connection if the server is gone.

          The PINGs that follow a timeout or a cancel stop at three, idle
          ones included, until the server sends a part of a response: gRPC's
          servers close a connection at the fourth. Past that, if the server
          has been silent for a second, the next requests go to a new
          connection, and those in progress carry on.

          A connection has at most one PING waiting for its answer. *)
  max_lifetime : float;
      (** Seconds a connection is used for, give or take 10%. It then takes
          no new request, and closes once its requests are done. So a
          connection that is always busy, and never goes idle, still
          follows the changes on the server's side, such as a new address
          or new machines. *)
  non_idempotent_reuse : float;
      (** A request that may not be sent twice, such as a POST, reuses an
          HTTP/1.1 connection only if that connection was used in the last
          [non_idempotent_reuse] seconds. Otherwise it gets a new
          connection. A server may close a connection idle for longer just
          as the request goes out, and then nobody knows whether it
          processed the request. [0.] gives each such request a new
          connection. The drivers' clock counts the time that the machine
          spends suspended, so a connection idle since before a suspension
          is not reused. *)
  queue_timeout : float;
      (** Seconds a request may wait for a connection. It then fails with a
          [`Timeout] in the phase [`Queue], and [sent = false]. A request waits
          when its host has [max_connections] busy connections, or when an
          HTTP/2 server takes no more requests at once. The time to open a
          connection for it does not count: see [connect_timeout]. [0.] never
          waits for a busy connection, and [infinity] sets no limit. A client
          cannot be made with a negative value or [nan] ([Invalid_argument]). *)
  response_timeout : float;
      (** Seconds a request may go without progress before its response's status
          and headers arrive. It then fails with a [`Timeout] in the phase
          [`Response]. The clock starts when the request gets a connection, and
          starts again each time a piece of its body is written. So a long
          upload is not cut off, but one that the server stops reading is. Once
          the body is written, this is the time the server takes to answer. A
          server that may think for longer, such as a language model's, needs
          more. [infinity] turns the limit off, and a request can have its own
          (see {!S.with_response}). *)
  read_timeout : float;
      (** Seconds that {!S.Body.next} may wait for the next bytes of a body. The
          body then fails with a [`Timeout] in the phase [`Body], and the
          request ends, as with {!S.Body.abort}. Only the time spent waiting
          counts. A stream of events that may stay quiet for longer, such as
          server-sent events, needs more. [infinity] turns the limit off, and a
          request can have its own (see {!S.with_response}). *)
  fail_fast : float;
      (** Seconds during which, after a connection to a host failed to
          open, new requests to that host fail at once with [`Connect] and
          the reason of that failure, also when it was a timeout, instead
          of each waiting for its own [connect_timeout]. A
          connection that opens ends it, and requests already waiting are
          not affected. [0.] turns it off. *)
  decompress : bool;
      (** Whether requests ask for decompression, and decompress what comes
          back. A request can decide for itself (see {!S.with_response}). A
          request does not ask when it has its own [Accept-Encoding] header,
          in which case the caller gets the body as the server sent it, nor
          when it has a [Range] header, nor for HEAD.

          httpc asks for gzip, and for the formats in [decoders], if any. If the
          response uses one of them, its body is decompressed as you read it,
          and the [Content-Encoding] and [Content-Length] headers are removed.
          Other responses are left as they are: those in another format, those
          compressed several times (such as [gzip, gzip]), and 204 and 304
          responses. *)
  decoders : decoder list;
      (** Compression formats to support besides gzip, when [decompress] is on.
          None by default. In [Accept-Encoding], they come before gzip.
          [max_decompressed] applies to them too. *)
  max_decompressed : int;
      (** The most bytes that a decompressed body may give. Past that, the
          body fails with [`Too_large], and the request ends, as with
          {!S.Body.abort}. Compression can shrink repeated bytes about a
          thousand times, so a megabyte of gzip can become a gigabyte. The
          limit is the same for every request of a client, so a larger
          download needs a client with a larger limit. Bodies that are not
          decompressed have no limit, but {!S.Body.to_string} can set one.
          Neither limit stops a body that never gives a byte, such as gzip
          data with an endless file name: a timeout or a cancellation
          does. *)
  proxy : proxy;
      (** The proxy that requests go through, if any. httpc supports
          http://, https://, socks5:// and socks5h:// proxies. A proxy of
          another kind, such as socks4://, fails the requests that would
          use it, with [`Connect] and [sent = false].

          Through an http:// or https:// proxy, an http request goes to the
          proxy with its whole URL ([GET http://host/path]). The connections
          to a proxy carry the requests for every host, and
          [max_connections] counts the proxy's connections. An https
          request asks the proxy to open a tunnel to the host (with
          CONNECT), then runs TLS with the host through it: the tunnel is
          the host's connection. If the proxy refuses the tunnel, with a
          status other than 2xx, the request fails with [`Connect] and
          [sent = false], and the error gives the status but not the body.
          A user and a password in the proxy's URL go to the proxy only, as
          [Proxy-Authorization: Basic], and error messages leave them out.

          With an https:// proxy, the client first runs TLS with the proxy,
          checking its certificate with [tls] as it checks a server's, and
          offering HTTP/1.1 only. The client certificate is not sent to the
          proxy; with OpenSSL, though, the driver's context serves the
          proxy too, certificate included. An https request then runs TLS
          with the host inside the TLS with the proxy. That needs
          ocaml-tls ([Ocaml_tls] or [Ocaml_tls_deferred]): with [Runner_tls], such requests fail with
          [`Connect] and [sent = false], while http and ws requests go
          through. With [No_tls], every request through an https:// proxy
          fails.

          Through a SOCKS5 proxy (RFC 1928), every request, http or https,
          goes through a tunnel to its host. With socks5://, the client
          resolves the host's name and gives the proxy its first address;
          with socks5h://, the proxy resolves it. A user and a password in
          the URL go to the proxy (RFC 1929). A refusal fails the request
          with [`Connect] and [sent = false], and the error gives the
          proxy's reply code.

          [connect_timeout] covers the proxy's TLS and tunnel too. *)
  cleartext : cleartext;
      (** Which hosts http and ws URLs may reach. By default, only this
          machine and the machines on its local link, such as a cloud's
          metadata server ([http://metadata.google.internal]), so that a URL
          written [http://] by mistake does not send credentials across the
          network unencrypted. A refused request fails with [`Connect] and
          [sent = false]. An https request through a proxy is not affected,
          since it travels encrypted, through a tunnel.

          The password of a proxy is another matter: see
          [cleartext_proxy_password]. *)
  cleartext_proxy_password : bool;
      (** Whether the password of a proxy may travel unencrypted.

          If the URL of an http://, socks5:// or socks5h:// proxy contains a
          password, httpc has to send it to the proxy unencrypted, even for an
          https request. By default, this is [false], and [cleartext] decides:
          with [Cleartext_local], the proxy must be local; with
          [No_cleartext], the request fails; with [Cleartext_anywhere], the
          password is sent. A refused request fails with [`Connect] and
          [sent = false].

          It is better to use an https:// proxy, which protects the password.
          If you cannot, and you trust the network between you and the proxy,
          set this to [true]. http URLs still follow [cleartext]. *)
  sensitive_headers : string list;
      (** Headers that HTTP/2's header compression must never remember.
          HTTP/2 sends a header value that it has sent before as a short
          reference to it. An attacker who can add text to the requests and
          watch their size could then guess a secret, one byte at a time. A
          header is never remembered, and always sent in full, when its
          name, in lowercase, contains one of these strings. The default
          list covers [Proxy-Authorization], [X-Api-Key] and
          [X-Shopify-Access-Token], among others. *)
  tls_tracing : bool;
      (** Lets ocaml-tls write everything that TLS protects, passwords and
          tokens included, to the program's debug logs. [false] by default:
          see {{!Httpc.Client.section-logs}Secrets in debug logs}. It has no
          effect with OpenSSL. *)
}

val default_config : config
(** The default configuration. To change a setting, start from it:
    [{ default_config with max_connections = 4 }]. Later versions may add
    fields, and code written this way keeps working.

    - [max_connections = 8]
    - [idle_timeout = 30.]
    - [http2_idle_timeout = 90.]
    - [http2_idle_ping = 20.]
    - [http2_idle_ping_interval = 30.]
    - [http2_busy_ping = infinity]: no PINGs while busy
    - [http2_stream_window = 4 * 1024 * 1024]: 4 MiB
    - [connect_timeout = 20.]
    - [protocols = [`Http1; `Http2]]
    - [ping_timeout = 5.]
    - [max_lifetime = 600.]
    - [non_idempotent_reuse = 5.]
    - [queue_timeout = infinity]: no limit
    - [response_timeout = 60.]
    - [read_timeout = 60.]
    - [fail_fast = 0.]: off
    - [decompress = false]
    - [max_decompressed]: 64 MiB
    - [proxy = From_env]
    - [cleartext = Cleartext_local]
    - [cleartext_proxy_password = false]
    - [sensitive_headers]: ["auth"] (for [Authorization], [X-Auth],
      [Authentication]), ["cookie"], ["key"], ["token"], ["secret"],
      ["password"], ["session"] and ["signature"] *)

(** {1 Errors}

    A request that fails gives an {!error}. Its [sent] field says whether
    the server may have processed the request. When it is [false], the
    server did not process it, and will not, whatever its method. *)

type phase =
  [ `Prepare
    (** Before the client had the request: in the functions that a layer above
        it calls first, such as [navette-httpc-session]'s [prepare]. The
        client itself never gives this case. *)
  | `Queue  (** Waiting for a connection, with none being opened for it. *)
  | `Connect
    (** Waiting for a connection that was being opened for it. The
        limit may be the request's, or the connection's own
        [connect_timeout]: see {!type-limit}. *)
  | `Response
    (** The request had a connection, and its response's headers had not
        arrived. This includes sending the request's body. *)
  | `Body  (** Reading the response's body. *) ]
(** What a request was doing when its time ran out, whichever limit that was. *)

type limit =
  [ `Queue_timeout  (** [queue_timeout], of {!config}. *)
  | `Connect_timeout  (** [connect_timeout], of {!config}. *)
  | `Start_timeout  (** The request's [start_timeout]. *)
  | `Attempt_timeout  (** The request's [attempt_timeout]. *)
  | `Response_timeout
    (** [response_timeout], the request's or the one of {!config}. *)
  | `Headers_timeout
    (** The request's [headers_timeout], or the one of its
        [navette-httpc-session]. *)
  | `Total_timeout  (** The request's [total_timeout]. *)
  | `Read_timeout  (** [read_timeout], the request's or the one of {!config}. *)
  | `Idle_timeout  (** The limit set by {!S.Body.set_idle_timeout}. *) ]
(** Which limit ran out: the first one reached. *)

type timeout = {
  phase : phase;  (** What the request was doing. *)
  limit : limit;  (** Which limit ran out. *)
}

type error = {
  sent : bool;
      (** [true] when a byte of the request was written, or may still be, and
          the server did not refuse it: the server may have processed the
          request, or may do so later. [false] means that it did not, and
          will not. Over HTTP/2, [sent] can be [true] even when no byte of
          the request left: one that times out behind a write that waits is
          still written once the write goes on. Nor does it depend on the
          request's stream: the headers go first, so that [sent] can be [true]
          when the stream was never asked for a piece. *)
  reused : bool;  (** Whether the connection had carried a request before. *)
  reason :
    [ `Url of string
      (** The URL cannot be used: it is not http or https, or it has
          characters that a URL does not allow, such as spaces or line
          breaks, which must be percent-encoded. Or the client cannot
          speak its scheme: https with [No_tls], or a scheme that none of
          its [protocols] carries. *)
    | `Invalid_request of string
      (** The method, or a header's name or value, has characters that
          HTTP does not allow, such as line breaks, which would change the
          request if they were written. Or the method is CONNECT, which
          httpc sends only itself, for the proxy of {!config}. *)
    | `Connect of string
      (** The connection could not be opened: TCP or TLS failed, or
          the proxy could not be reached, refused, or would not open the
          tunnel. One that takes longer than [connect_timeout] gives
          a [`Timeout] in the phase [`Connect] instead. *)
    | `Client_closed  (** {!S.close} was called before the request. *)
    | `Aborted
      (** The program gave up the response before its end: with
          {!S.Body.abort}, by leaving {!S.with_response}, or by closing the
          client. *)
    | `Timeout of timeout
      (** A limit passed: which one, and what the request was doing then. *)
    | `Closed_before_response
      (** The connection closed before any byte of the response, or, if it had
          carried a request before, was reset. *)
    | `Malformed_response of string
      (** The response breaks HTTP: a bad status line or header, a body
          shorter than its length, or headers too large, for instance. *)
    | `Failed of string
      (** The connection failed after it opened: it was lost, it closed before
          the response's end, or the server broke HTTP/2. *)
    | `Reset of int
      (** An HTTP/2 server reset the request's stream before the response's
          end, with this error code (RFC 9113, section 7): 2 is
          INTERNAL_ERROR, 8 CANCEL, 11 ENHANCE_YOUR_CALM. A server may send
          codes that the RFC does not define. The connection carries on. The
          server may have processed the request, unlike with [`Refused], which
          stands for the code 7, REFUSED_STREAM. *)
    | `Refused
      (** An HTTP/2 server declined the request before processing it. It
          can be sent again. *)
    | `Body of string  (** The request's body failed. *)
    | `Decompression of string
      (** The response's body is not valid gzip data, or ends in the middle
          of it ([decompress]). *)
    | `Too_large of int
      (** The response's body is larger than the limit, in bytes: that of a
          decompressed body ([max_decompressed]), or the one given to
          {!S.Body.to_string}. *)
    ];
}
(** Why a request failed. [reason] may gain cases in later versions, so a
    match on it should end with a case for the others. *)

val error_to_string : error -> string

val is_retryable_unsent : error -> bool
(** Whether it makes sense to send the request again, whatever its method. This
    is [true] if the server did not process the request ([e.sent] is [false]),
    unless it would fail again: the request itself is not valid ([`Url _] and
    [`Invalid_request _]), the client is closed ([`Client_closed]), or the
    program gave the request up ([`Aborted]). *)

(** {1 Connection events} *)

type goaway = {
  last_stream : int;  (** The last stream that the server may process. *)
  code : int;  (** HTTP/2's error code: 0 is NO_ERROR. *)
  debug : string;  (** The first 1024 bytes of its debug data. *)
}
(** What an HTTP/2 server says when it closes a connection. The server chooses
    [debug], which may be any bytes at all: do not trust it. *)

type connect_timeout = {
  after : float;  (** The [connect_timeout] that passed, in seconds. *)
  phase : [ `Tcp | `Proxy | `Tls | `Http2 ];
      (** What the connection was doing:

          - [`Tcp]: finding the host's address, or connecting to it;
          - [`Proxy]: reaching the proxy, or waiting for it to open the
            tunnel;
          - [`Tls]: the TLS handshake with the host;
          - [`Http2]: waiting for the server's HTTP/2 settings. *)
}
(** A connection that took too long to open. *)

type event_kind =
  [ `Connected of [ `Http1 | `Http2 ]
    (** The connection can carry requests: TLS is done and, over HTTP/2, the
        server's settings have come. *)
  | `Connect_failed of string
    (** It could not be opened. This is its last event. *)
  | `Connect_timeout of connect_timeout
    (** It took longer than [connect_timeout] to open. This is its last
        event. *)
  | `Goaway of goaway
    (** An HTTP/2 server closes it. New requests go on another connection, and
        those in progress carry on. A server may send several. Before
        [`Connected], it makes the connection fail. *)
  | `Ping_sent of [ `Busy | `Idle | `Check ]
    (** The client sent an HTTP/2 PING: [`Busy] for [http2_busy_ping], [`Idle]
        for [http2_idle_ping], and [`Check] after a request that timed out or
        was cancelled, to know whether the server is still there (see
        [ping_timeout]). A connection
        has one PING at a time: no other is sent, whatever the reason, until
        the answer. *)
  | `Ping_acked of float  (** The answer came, that many seconds later. *)
  | `Closed of string option
    (** It is closed, and this is its last event. The message says why it
        failed. It is [None] if the server or the client closed it in an
        orderly way, even before [`Connected]. *)
  ]

type event = {
  connection : int;
      (** The connection's number: the client numbers them from 1, in the order
          that it opens them. *)
  host : string;
  port : int;
      (** Where the connection leads. Through a proxy's tunnel, this is the
          destination; a connection to a proxy that the http requests of every
          host share gives the proxy. *)
  what : event_kind;
}
(** What happens to a client's connections, for [on_event] of the drivers'
    [create]. Every connection ends with one [`Connect_failed],
    [`Connect_timeout] or [`Closed], also when it carries another protocol
    ({!S.upgrade}). With Eio, those still open when the switch ends may have
    none. {!event_kind} may gain cases in later versions. *)

type connection_info = {
  connection : int;  (** Its number, as in {!type-event}. *)
  host : string;
  port : int;
  protocol : [ `Http1 | `Http2 ] option;  (** [None] while it opens. *)
  requests : int;  (** The requests in progress. *)
  age : float;  (** Seconds since it began to open. *)
  leaving : bool;
      (** It takes no new request, and closes once those in progress end. *)
}
(** A connection, for {!S.connection_list}. *)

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
          connection that the client closed itself, after a timeout for
          instance. *)
  retired : int;  (** Connections that left the pool past [max_lifetime]. *)
  goaways : int;
      (** HTTP/2 connections that left after a GOAWAY without an error. *)
  requests : int;
      (** Requests handed to a connection. A request sent twice counts
          twice. *)
  reused : int;
      (** Of those, the ones on a connection that had carried a request
          before. *)
  sent_again : int;
      (** Requests sent a second time, at once (see
          {{!Httpc.Client.section-retries}When a request is sent twice}). *)
  unanswered_pings : int;
      (** HTTP/2 connections given up because a PING got no answer within
          [ping_timeout]. *)
  idle_pings : int;  (** PINGs sent to idle HTTP/2 connections. *)
  busy_pings : int;
      (** PINGs sent to HTTP/2 connections with requests in progress
          ([http2_busy_ping]). *)
}
(** Later versions may add fields. *)

(** {1 The client} *)

(** What every driver gives, besides its own [create]. Later versions may add
    functions. *)
module type S = sig
  type 'a io

  type t
  (** A client: a pool of connections and its configuration, shared by any
      number of requests. A client is not safe to use from several domains
      at once: make one in each domain. *)

  (** A request's body. *)
  type body =
    | Empty
    | String of string
    | Stream of {
        length : int64 option;
        next : unit -> string option io;
        release : unit -> unit;
      }
        (** A body sent piece by piece. Use {!val-stream} to build one.

            [next] gives the body's pieces, then [None]. Without [length],
            the body is sent chunked over HTTP/1.1.

            The client calls [release] exactly once, when it no longer needs
            the stream. Use it to close what the stream reads from, such as a
            file. The client calls it:

            - after the last piece;
            - when [next] fails;
            - when the request fails, times out or is cancelled, even if it was
              never sent;
            - when the response ends before the whole body was sent, for
              instance if the server refuses the upload.

            In the last two cases, a call to [next] may still be waiting. The
            client no longer needs its result, so [release] should make it
            return. [release] must not block. An exception that it raises does
            not change the request's result: it goes to the client's
            [on_error]. *)

  val stream :
    ?length:int64 ->
    ?release:(unit -> unit) ->
    (unit -> string option io) ->
    body
  (** [stream ?length ?release next] is [Stream { length; next; release }]. By
      default, the length is unknown and [release] does nothing. *)

  (** A response's body. *)
  module Body : sig
    type t
    (** A response's body, as it arrives. *)

    val next : t -> (string option, error) result io
    (** The next piece of the body, or [None] at its end. If the server or the
        connection fails, the pieces that came before come first, then the
        error. The connection waits while no piece is asked for. Each piece is a new string:
        {!next_slice} avoids that copy, which matters for large bodies. *)

    type slice = { buf : Bigstringaf.t; off : int; len : int }
    (** [len] bytes of [buf], from [off]. *)

    val next_slice : t -> (slice option, error) result io
    (** Like {!val-next}, without copying the piece. The slice stays valid until
        the next call on this body ({!val-next}, {!next_slice}, {!iter_slices},
        {!abort} or {!to_string}), even if a timeout ends the body before. A
        decompressed body gives slices of at most 16 KiB. *)

    val iter_slices : t -> (slice -> unit) -> (unit, error) result io
    (** [iter_slices b f] reads the rest of the body, and calls [f] on each
        slice. A slice is valid only until [f] returns, and [f] cannot wait.
        This is the fastest way to read a large body. If [f] raises an
        exception, the body is aborted, and [iter_slices] raises the same
        exception. *)

    val fold : t -> init:'a -> ('a -> string -> 'a io) -> ('a, error) result io
    (** [fold b ~init f] reads the rest of the body, and calls [f] on each
        piece, with the result of the previous call, or [init] for the first.
        It waits for [f] before it reads the next piece. If [f] raises an
        exception, the body is aborted, and [fold] raises the same
        exception. *)

    val iter : t -> (string -> unit io) -> (unit, error) result io
    (** [iter b f] is like {!fold}, without a result to pass on. Unlike
        {!iter_slices}, it copies each piece, and [f] can wait, for instance to
        write the piece to a file. *)

    val abort : t -> unit
    (** Stops the body at once. Over HTTP/1.1, that closes the connection.
        Over HTTP/2, it resets the request's stream, and the connection
        carries on. Later reads fail with [`Aborted]. A body already read to
        its end is not affected. *)

    val set_idle_timeout : t -> float -> unit
    (** [set_idle_timeout b d] aborts the body if it gives no piece for [d]
        seconds. Later reads then fail with a [`Timeout] in the phase [`Body].
        Unlike [read_timeout], this also counts the time when nobody is reading.
        So it frees the connection if the program forgets the body. The time
        starts again with each piece. [infinity] turns the limit off. Raises
        [Invalid_argument] if [d] is [nan] or [<= 0.]. *)

    val to_string : ?max:int -> t -> (string, error) result io
    (** The rest of the body. With [max], a body longer than [max] bytes
        fails with [`Too_large], and the request ends, as with {!abort}.
        It is a way, for instance, to keep the body of an error response
        without reading all that a server sends. *)

    val to_string_prefix : max:int -> t -> (string * bool, error) result io
    (** [to_string_prefix ~max b] is [(s, truncated)], where [s] is the rest of
        the body, up to [max] bytes. If the body is longer, [truncated] is
        [true], and what follows is dropped, as with {!abort}. Raises
        [Invalid_argument] if [max < 0]. *)

    val trailers : t -> (string * string) list
    (** The response's trailers: headers that the server sends after the
        body, such as gRPC's [grpc-status]. They are known once {!val-next},
        {!next_slice} or {!to_string} has reached the body's end. Before
        that, after an error or {!abort}, and for a response without
        trailers, this is [[]].

        A request says that it accepts trailers with a [TE: trailers]
        header, which gRPC's servers require. Trailers are checked as
        headers are. A pseudo-header (a name starting with [:]), a name or
        a value that a header may not have, or a block of trailers larger
        than 256 KiB (64 KiB over HTTP/1.1) fails the body with
        [`Malformed_response]. Over HTTP/1.1, the connection then
        closes. *)
  end

  type 'body response_of = {
    status : int;
    headers : (string * string) list;
    body : 'body;
  }
  (** A response: its status, its headers, and its body. *)

  type response = Body.t response_of
  (** A response whose body arrives as it is read. *)

  val request :
    t ->
    ?start_timeout:float ->
    ?attempt_timeout:float ->
    ?headers_timeout:float ->
    ?response_timeout:float ->
    ?read_timeout:float ->
    ?total_timeout:float ->
    ?idempotent:bool ->
    ?decompress:bool ->
    ?headers:(string * string) list ->
    ?body:body ->
    ?max:int ->
    meth ->
    string ->
    (string response_of, error) result io
  (** [request t meth url] sends a request, and returns its response with the
      whole body, as a string. This is the simplest way to make a request. Any
      status gives [Ok], even a [404] or a [500].

      The body is kept in memory. With [max], a body longer than [max] bytes
      fails with [`Too_large]; without it, there is no limit. To read a body
      piece by piece, use {!with_response}, which also describes the other
      optional arguments. *)

  val with_response :
    t ->
    ?start_timeout:float ->
    ?attempt_timeout:float ->
    ?headers_timeout:float ->
    ?response_timeout:float ->
    ?read_timeout:float ->
    ?total_timeout:float ->
    ?idempotent:bool ->
    ?decompress:bool ->
    ?headers:(string * string) list ->
    ?body:body ->
    meth ->
    string ->
    (response -> ('a, error) result io) ->
    ('a, error) result io
  (** [with_response t meth url f] sends a request, and gives its response to
      [f] once the status and the headers have arrived. The result is [f]'s, or
      the error if there was no response. A function that reads the body can
      thus return what {!Body.fold}, {!Body.iter} or {!Body.to_string} gave.
      For errors of its own, it can return a result in the [Ok]:
      [Ok (Error my_error)].

      When [f] returns, raises or is cancelled, httpc ends the body if [f] did
      not read all of it, so that the connection never waits for a reader that
      has gone. A body read after [f] returns fails with [`Aborted], unless [f]
      read it to its end.

      [url] is an absolute http or https URL. [headers] are sent as they are.
      httpc adds [Host], the body's length, and with [decompress],
      [Accept-Encoding] (see {{!Httpc.Client.section-sent}What is sent}). By
      default, [headers] and [body] are empty.

      A body read to its end, with {!Body.to_string}, or with {!Body.next}
      until it gives [None], leaves its connection in the pool. So does a
      short body that has already arrived in full. Any other body left
      unread closes an HTTP/1.1 connection, and resets the request's
      stream on an HTTP/2 connection.

      [start_timeout] limits the time, in seconds, that the request may wait for
      a connection, including the time to open one. It does not cover sending
      the request: unlike [headers_timeout], it suits a long upload. If the
      client sends the request again, the wait for another connection counts
      too. When it runs out, [sent] is [false], unless the request had been sent
      before. With [0.], the request only takes a connection that is ready.

      [attempt_timeout] limits the whole wait, in seconds, from the moment the
      request gets a connection to the end of its response's headers.
      [response_timeout] and [read_timeout] replace the configuration's for this
      request: they limit the time without progress.

      [headers_timeout] limits the time in seconds from the call until the
      response's headers arrive, including the wait for a connection, its
      opening and any second attempt. [total_timeout] also covers reading the
      body. The first limit reached ends the request with [`Timeout]. Raises
      [Invalid_argument] if [start_timeout], [headers_timeout] or
      [total_timeout] is negative, [nan], or finite and [1e9] or more: they are
      durations, not dates.

      [idempotent] says whether the request may be sent twice. By default it is
      [true] for GET, HEAD, PUT, DELETE, OPTIONS and TRACE. A request that
      may not be sent twice reuses an HTTP/1.1 connection only if that
      connection was used in the last [non_idempotent_reuse] seconds;
      otherwise it gets a new one.

      [decompress] replaces the configuration's for this request.

      A request with a body and an [Expect: 100-continue] header waits,
      over HTTP/1.1, for the server's [100 Continue] before sending its
      body, for a second at most. If a final response, such as 401 or 413,
      comes first, the body is not sent, and the connection closes after
      the response. Over HTTP/2, the body goes at once. *)

  val send :
    t ->
    ?start_timeout:float ->
    ?attempt_timeout:float ->
    ?headers_timeout:float ->
    ?response_timeout:float ->
    ?read_timeout:float ->
    ?total_timeout:float ->
    ?idempotent:bool ->
    ?decompress:bool ->
    ?headers:(string * string) list ->
    ?body:body ->
    meth ->
    string ->
    (response, error) result io
  (** [send t meth url] is like {!with_response}, but returns the response
      itself, once its status and headers have arrived. Its body must then be
      read to its end, or aborted with {!Body.abort}, to free the connection.
      Use it when the body is read after the function that got the response has
      returned. The optional arguments are those of
      {!with_response}.

      When requests race, as with [Lwt.pick] or [Eio.Fiber.first], use
      {!with_response}. A response that arrives just as its request is
      cancelled may still be returned, and the race then drops it, with a
      body that nobody will read. *)

  (** A connection handed over after [101 Switching Protocols], for a
      WebSocket for instance. It carries the bytes of the new protocol,
      both ways, as they are. The connection is yours, out of the pool,
      until {!Upgraded.close}. *)
  module Upgraded : sig
    type t

    val headers : t -> (string * string) list
    (** The headers of the 101 response. A WebSocket client checks
        [Sec-WebSocket-Accept] here. *)

    val read : t -> (string option, error) result io
    (** The next bytes from the server, starting with those that came right
        after the 101, or [None] once the server has closed the connection.
        The connection waits while no read is asked for. There is no
        timeout, not even [read_timeout], since a session may stay quiet
        for long: the protocol's own pings, if it has any, detect a server
        that has gone. A cancelled read leaves the connection open, and the
        bytes it was waiting for go to the next read. *)

    val read_slice : t -> (Body.slice option, error) result io
    (** Like {!val-read}, but does not copy the bytes, like
        {!Body.next_slice}. *)

    val write : t -> string -> (unit, error) result io
    (** Sends bytes, and returns once they are handed to the socket. Writes
        go out in the order they are made, from any number of fibers, and
        alongside a read in progress. A write has no time limit: to a peer
        that reads nothing, it waits until {!val-close}, which ends it with an
        error, as it ends every write that waits. *)

    val close : t -> unit
    (** Closes the connection at once. What was written and not sent yet is
        sent first, and over TLS, the TLS closing message goes last. *)

    (** {2 Time}

        Timers and background tasks, for protocols that need them. For instance,
        a WebSocket sends pings, and limits how long closing may take. *)

    val with_timeout :
      t -> float -> (unit -> 'a io) -> [ `Ok of 'a | `Timeout ] io
    (** [with_timeout u d f] runs [f ()] for at most [d] seconds, then cancels
        it and returns [`Timeout], like {!Io.with_timeout}. *)

    val timer : t -> float -> (unit -> unit) -> unit -> unit
    (** [timer u d f] calls [f ()] in [d] seconds, unless the function it
        returns is called first. [f] must not block or raise. *)

    val spawn : t -> (unit -> unit io) -> unit
    (** [spawn u f] runs [f ()] in the background. If it raises, the
        exception is dropped. With Eio, it ends with the client's switch at
        the latest. *)
  end

  val upgrade :
    t ->
    ?start_timeout:float ->
    ?attempt_timeout:float ->
    ?headers_timeout:float ->
    ?response_timeout:float ->
    ?read_timeout:float ->
    ?headers:(string * string) list ->
    protocol:string ->
    meth ->
    string ->
    ([ `Upgraded of Upgraded.t | `Response of response ], error) result io
  (** [upgrade t ~protocol meth url] asks the server to switch the connection
      to [protocol] (the [Upgrade] header), for a WebSocket for instance. For a
      WebSocket, [protocol] is ["websocket"], [meth] is [`GET], and [headers]
      has [Sec-WebSocket-Key] and [Sec-WebSocket-Version]. httpc sets the
      [Connection] and [Upgrade] headers. The URL may be ws or wss, which mean
      http and https here. The request has no body.

      The request goes over HTTP/1.1, on connections kept apart from the
      others. A connection that switches leaves the pool, so a long
      session takes no place from other requests. Through a proxy, the
      request goes through a tunnel, even for an unencrypted ws:// URL,
      since a proxy that forwards requests would not pass the switch on.
      The timeouts are those of {!with_response}, up to the 101.

      The result is [`Upgraded] when the server switched to [protocol]. A
      101 that names another protocol, or none, fails with
      [`Malformed_response]. The result is [`Response] when the server
      answered otherwise, such as with a 401: an ordinary response, whose
      body is read as {!send}'s, and to which [read_timeout] applies. *)

  val connections : t -> int
  (** Connections open or opening, for all hosts. *)

  val connection_list : t -> connection_info list
  (** The connections, the oldest first. Unlike {!connections}, it includes
      those that have left the pool and finish their requests. *)

  val stats : t -> stats
  (** What happened so far, for all hosts. *)

  val close : t -> unit
  (** Closes the client. New requests fail with [`Client_closed]. Those made
      before carry on, including those that wait for a connection, and the
      connections close when they are idle. [close] returns at once: nothing
      waits for the requests in progress, but with Eio, the end of the switch
      closes their connections. *)

  val error_to_string : error -> string
  (** The same as {!Httpc.Client.error_to_string}. *)

  val is_retryable_unsent : error -> bool
  (** The same as {!Httpc.Client.is_retryable_unsent}. *)

  (** The driver's basic concurrency operations. They are for libraries that
      work with any driver, such as [Httpc_session]. *)
  module Io : sig
    val report : t -> exn -> unit
    (** Gives an exception to the client's [on_error], and ignores what
        [on_error] itself raises. *)

    val return : 'a -> 'a io
    val bind : 'a io -> ('a -> 'b io) -> 'b io
    val map : ('a -> 'b) -> 'a io -> 'b io
    val fail : exn -> 'a io
    val catch : (unit -> 'a io) -> (exn -> 'a io) -> 'a io
    val protect : (unit -> 'a io) -> finally:(unit -> unit) -> 'a io

    val now : unit -> float
    (** The time in seconds, from a clock that never goes back. Use it to
        measure durations. It is not the date. *)

    val sleep : t -> float -> unit io
    (** [sleep t d] waits [d] seconds, or not at all if [d <= 0.]. Raises
        [Invalid_argument] if [d] is infinite, [nan], or [1e9] or more. *)

    val with_timeout :
      t -> float -> (unit -> 'a io) -> [ `Ok of 'a | `Timeout ] io
    (** [with_timeout t d f] runs [f ()] for at most [d] seconds, then cancels
        it and returns [`Timeout]. [infinity] sets no limit, and [0.] returns
        [`Timeout] at once. Raises [Invalid_argument] if [d] is [nan], negative,
        or finite and [>= 1e9]. *)

    (** A semaphore, to limit how many tasks do something at the same time. *)
    module Semaphore : sig
      type t

      val create : int -> t
      (** [create n] is a semaphore that lets [n] tasks through at once. Raises
          [Invalid_argument] if [n <= 0]. *)

      val use : t -> (unit -> 'a io) -> 'a io
      (** [use s f] runs [f ()], after waiting for its turn if too many tasks
          are running. The next task can start when [f ()] returns, raises or is
          cancelled. *)
    end
  end
end

(** {1 Writing your own driver}

    The drivers are built from the parts below. You need them only to run
    httpc over another concurrency library or another kind of socket. *)

exception Handshake_refused of string
(** For a driver with its own TLS. With TLS 1.3, the client's side of the
    handshake ends before the server has checked the client's
    certificate, which the server may refuse, or want and not get. The
    server's alert then arrives in place of the first bytes that the
    client reads, possibly after a request was written. A driver's TLS
    ({!RUNNER.start_tls}) fails that read with this exception and a
    message, when the alert is about the handshake and comes before any
    data. The request then fails with [`Connect], and [sent = false],
    since the server did not process it. *)

exception Input_cut
(** For a driver with its own TLS. A read fails with this exception when the TCP
    connection ends, but the server has not sent TLS's closing message
    (close_notify). Anyone between the client and the server can cause this. If
    the response's body has neither a length nor chunks, only the end of the
    connection marks its end. It may then be cut short, so the request fails.
    For other responses, this is an ordinary end of the connection. *)

(** What a driver gives the client: concurrency, a clock, sockets and,
    optionally, its own TLS. It is only for writing a driver, and may change in
    any version. *)
module type RUNNER = sig
  include Navette_wire.Runner.S
  (** Promises, tasks, timers and sockets, as httpd's drivers give them
      too. A socket from {!start_tls} fails a read with
      {!Httpc.Client.Handshake_refused} when the server refused a TLS 1.3
      handshake that [start_tls] had seen end, and with
      {!Httpc.Client.Input_cut} at an end without TLS's closing message. *)

  val with_timeout :
    scope -> float -> (unit -> 'a io) -> [ `Ok of 'a | `Timeout ] io
  (** [with_timeout scope d f] runs [f ()] for at most [d] seconds (finite,
      positive), cancelling or interrupting it and returning [`Timeout] if [d]
      elapses first. *)

  val connect :
    scope ->
    host:string ->
    port:int ->
    local_only:bool ->
    on_cancel:((unit -> unit) -> unit) ->
    socket io
  (** A TCP connection. It fails with [Failure] and a message. With
      [local_only], it connects only to the host's local addresses
      ({!Httpc.Happy_eyeballs.is_local}), and fails with
      {!Httpc.Happy_eyeballs.refused_message} if the host has no other.
      The drivers resolve and connect with
      {!Httpc.Happy_eyeballs.Make.connect_host}.

      It calls [on_cancel] with a function that stops it, which the client
      calls when [connect_timeout] passes. The attempts then end, their
      sockets close, and [connect] fails with [Failure]. A socket that
      connected all the same may still be returned, and the client closes
      it. *)

  val resolve : scope -> string -> Ipaddr.t list io
  (** [resolve scope name] gives the addresses of a host's name: IPv6 ones
      first, then IPv4 ones, each family in the resolver's order. It gives
      [[]] if there are none, or fails with [Failure] and a message. The
      client calls it for a socks5:// proxy, to which it gives the first
      address. *)

  val start_tls :
    scope ->
    socket ->
    host:string ->
    port:int ->
    alpn:string list ->
    (socket * string option) io
  (** [start_tls scope socket ~host ~port ~alpn] runs the driver's own TLS,
      such as OpenSSL, for [Runner_tls], on a socket from {!connect}. The
      socket leads to [host] and [port], directly or through a proxy's
      tunnel, or to an https:// proxy, in which case [host] and [port] are
      the proxy's, and [alpn] is [http/1.1] only. The server's certificate
      is checked against [host].

      The socket returned reads and writes plain bytes, and closing it
      closes [socket] too. The result also gives the protocol that the
      server chose among [alpn], if any. On failure, with [Failure] and a
      message, [socket] is closed. A driver without its own TLS fails. *)
end

(** The client, over a driver's runner. *)
module Make (R : RUNNER) : sig
  include S with type 'a io = 'a R.io

  val create :
    tls:tls ->
    ?certificate:certificate ->
    ?config:config ->
    ?on_error:(exn -> unit) ->
    ?on_event:(event -> unit) ->
    ?on_close:(unit -> unit) ->
    ?alive:(unit -> bool) ->
    R.scope ->
    t
  (** A client whose https connections are secured by [tls], with the
      client certificate [certificate], if any. [on_error] gets the exceptions
      raised by the [release] functions of requests' streams, and by
      [on_event]. By default, they are ignored. [on_event] is called at each
      {!type-event}, from inside the client: it must return at once, and must
      not use the client, but for [connection_list], [connections] and
      [stats]. To do more, it starts a task. Each driver's [create]
      calls it, with defaults for these arguments. [on_close] and [alive]
      are for drivers: the first {!S.close} calls [on_close], and [alive ()] is
      false once the scope runs no more tasks: requests then fail with
      [`Client_closed] rather than wait for one. *)
end
