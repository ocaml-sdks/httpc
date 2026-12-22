(** Requests, responses and the server, shared by every driver.

    A server runs a {!S.handler}, a function from a request to its response,
    for each request that comes on a connection. The driver accepts the
    connections, and gives each socket to the server. Each driver will
    include the signature {!S}, documented here, with a [create] and a way
    to listen of its own. This module gives {!Make}, which a driver applies
    to its runner, and which the tests apply to a virtual one.

    {1 Protocols}

    Over TLS, the protocol is the one that ALPN chooses: HTTP/2 when the
    client offers ["h2"] and the server's TLS configuration lists it in
    [alpn_protocols], HTTP/1.1 otherwise. In clear, a client that starts
    with HTTP/2's preface speaks HTTP/2 by prior knowledge (RFC 9113 §3.3),
    as gRPC's clients do, and any other speaks HTTP/1.1. The [protocols]
    field of {!config} limits the choice.

    {1 Requests and responses}

    The handler gets a request whose body arrives as it reads it, and
    returns a response whose body the server sends as it is produced. Both
    bodies wait for their reader: a handler that does not read the
    request's body stops the client after a window (HTTP/2) or the
    socket's buffers (HTTP/1.1), and a client that does not read the
    response stops the handler's stream likewise.

    The server sets the response's length: [Content-Length] for a body of
    a known length, [Transfer-Encoding: chunked] for a stream without a
    length over HTTP/1.1. A client of HTTP/1.0 does not know chunks: the end
    of the connection is then that of the stream. Over HTTP/2, the headers that HTTP/2 does not
    allow, such as [Connection], are left out, and names go in lowercase.
    The response to a HEAD request has the headers of the body, which is
    not sent. An HTTP/2 request's [:authority] is given as its [Host]
    header, when it has none, and its [Cookie] fields, which HTTP/2 lets a
    client split, as one. A request whose [Host] is not its [:authority] gets
    a [400] response, and does not reach the handler.

    So does a request whose method is not a token, whose target is not in
    one of the forms of RFC 9112 §3.2 ([*] only for [OPTIONS], an authority
    only for [CONNECT], a path from [/], or over HTTP/1.1 an [http] or
    [https] URL without a user), or has a byte outside visible ASCII or a
    [#], and one whose [Host] or [:authority] has a user, a path or a query
    ([@], [/], [?]). Over HTTP/1.1, a version other than 1.x gets a [505]
    response; the connection closes after either.

    A connection closes after the response to a request with both
    [Transfer-Encoding] and [Content-Length] (RFC 9112 §6.1), or to a
    [CONNECT] request, unless the handler upgrades it: what follows may not be
    a request.

    A request with [Expect: 100-continue] gets [100 Continue] automatically
    when the handler begins reading its body (over HTTP/1.1 and HTTP/2, never
    HTTP/1.0). If the handler responds without reading the body, [100 Continue]
    is not sent and the connection is closed over HTTP/1.1 (or the stream is
    reset over HTTP/2). Any other [Expect] value is rejected with [417
    Expectation Failed] without invoking the handler.

    A handler that raises gets a [500] response with an empty body, as does
    one whose response has a status from [100] to [199]: the server sends
    [100 Continue] itself, and [101] comes with {!S.upgrade}. A
    response's stream that raises ends the response: over HTTP/1.1, that
    closes the connection, and over HTTP/2, it resets the stream.

    {1 Clients that leave and abuse}

    A client may leave in the middle of a request: it closes the
    connection, or resets the request's stream over HTTP/2. A read of the
    request's body then fails with [`Ended], and the server stops waiting
    for the response's stream, and releases it, even while a call to its
    [next] is in progress (see {!S.type-body}).

    A client may also end its side of the connection once its requests
    are sent, and still read the responses; the server cannot tell such a
    client from one that has left, short of writing to it. So once the
    client's side has ended, over HTTP/1.1 as over HTTP/2, a response whose
    stream gives no piece for a second ([read_timeout], if shorter) ends as
    if the client had left, and the connection closes, which frees its place
    among [max_connections]. A stream that gives its pieces as it produces
    them, such as a file's, still reaches a client that only ended its side,
    and the writes tell whether it is there. A client may also vanish without
    ending its side, as a machine that sleeps does: only a write tells then.
    A stream that may stay quiet for long, such as one of server-sent events
    or a long poll, should send something every few seconds, a comment for
    server-sent events, so that a client that is gone does not keep its
    connection.

    Over HTTP/2, per-connection token buckets rate-limit stream resets
    ([RST_STREAM] from the client, and those that its errors make the server
    send) and control frames ([PING], [SETTINGS], [PRIORITY],
    zero-length non-[END_STREAM] [DATA], and non-[END_HEADERS]
    [CONTINUATION]). A client that exceeds these limits receives
    [GOAWAY(ENHANCE_YOUR_CALM)] and is disconnected. The [DATA] that was on
    its way when the server reset a stream, such as after a response that
    did not read the upload, does not count, up to the stream's window. A
    reset does not stop
    the request's handler: at most [max_concurrent_streams] handlers run at
    once for a connection, and further requests wait for one to end.

    A request's head may take 1 MiB over HTTP/1.1, past which the connection
    closes, without a [431] response, and 256 KiB over HTTP/2, uncompressed
    ([SETTINGS_MAX_HEADER_LIST_SIZE]), past which the request gets a [431]
    response. The number of header fields has no limit of its own, and
    {!Navette_kit.Headers.get} goes through the list: a handler that looks
    up many names in a head of many thousand fields pays for each. A
    client that does not read its responses is not read from either, past
    256 KiB of output.

    A request's body has no limit by default: {!S.Body.to_string} without
    [max] reads all of it. Give [max], or {!S.Body.set_limit}, or use
    [Httpd_router]'s [Middleware.max_body_size]. What the server holds of
    bodies that handlers have not read yet is bounded: over HTTP/1.1 by the
    socket's buffers, and over HTTP/2 by [stream_window] for a request and
    [connection_window] for a connection, 4 MiB by default, so 4 GiB over
    [max_connections] connections.

    Some limits are for each step, not for the whole, and a client that
    means harm can stretch them. [write_timeout] is for each write, and over
    HTTP/2 it starts again whenever the client lets some of the response
    through: a client that takes a few kilobytes every half minute keeps a
    large response, its connection, and whatever the handler holds for it,
    for days. There is no minimum rate, and no limit on a response's whole
    time: a handler that must bound it ends its stream after a while.

    [max_connections] bounds the memory that the connections take, not
    what one client may take of them. A connection that sends nothing lasts
    [header_timeout], 10 seconds by default: a client that opens a hundred
    connections a second, and sends nothing, keeps a server of 1024
    connections full, and others are then closed on accept. A server open
    to the Internet wants a proxy in front, or a limit for each address.

    When a connection closes while the client may still be sending, such as
    the rest of a body that the handler did not want, the server ends its
    output, and reads and drops what comes for a while: closing the socket at
    once could make the client lose the response. This lasts until the client
    closes, is silent for 5 seconds (1 second over HTTP/2), or for 30 seconds,
    or [read_timeout] if it is shorter. The connection still counts in
    {!S.connections}, and {!S.drain} waits for it. {!S.close} does not
    wait.

    {1 Protocol upgrades}

    Over HTTP/1.1, a handler may switch a connection to another protocol (such
    as WebSockets) by returning {!S.upgrade}, which sends [101 Switching
    Protocols] and hands the raw connection ({!S.Upgraded.t}) to a callback
    for full-duplex reading and writing.

    {1 Trailers}

    Response trailers supplied via {!S.val-response} are sent as trailing [HEADERS]
    over HTTP/2 and as a chunked trailer section over HTTP/1.1 (which switches
    the response to [Transfer-Encoding: chunked]). Over HTTP/1.0, response
    trailers are dropped. *)

(** {1 Configuration} *)

type protocol = [ `Http1 | `Http2 ]

type config = {
  protocols : protocol list;
      (** The protocols that clients may speak, both by default. Without
          [`Http2], ALPN never chooses it, and a client that speaks it in
          clear fails. Without [`Http1], a client in clear must speak
          HTTP/2, and over TLS, ALPN must choose it. *)
  max_concurrent_streams : int;
      (** HTTP/2: the requests that a connection carries at once, and the
          handlers that run at once for it, 100 by default. *)
  stream_window : int;
      (** HTTP/2: the bytes of a request's body that a client may send
          before the handler reads them, 1 MiB by default. *)
  connection_window : int;
      (** HTTP/2: the bytes of the bodies of all the requests of a
          connection together that a client may send before the handlers
          read them, 4 MiB by default: four streams' windows, so that one
          upload has the whole of its window even beside a few handlers that
          do not read yet. This bounds what a connection makes the server
          hold of bodies that nobody reads, and [max_connections] times
          this, 4 GiB by default, what clients can make it hold in all.
          When the bodies that nobody reads hold most of it, a handler that
          reads can wait for bytes that the client cannot send: once that
          read has waited [read_timeout], the requests whose handler has not
          read its body for [read_timeout] end, the one that holds the most
          first, until a stream's window is free and 1 MiB (or half the
          connection's window, if less), and the read waits again.
          With [read_timeout] at [infinity], they do not end. *)
  max_connections : int;
      (** The most connections served at once, 1024 by default. Extra
          connections are closed immediately on accept. *)
  header_timeout : float;
      (** Seconds allowed for the TLS handshake and the first request's head,
          and for any subsequent request's head once its first byte arrives,
          10 by default. [infinity] disables this timeout. *)
  idle_timeout : float;
      (** Seconds an idle connection with no active requests may stay open
          waiting for the next request, 60 by default. [infinity] disables
          this timeout. *)
  read_timeout : float;
      (** Seconds each read of a request's body ({!S.Body.next},
          {!S.Body.next_slice}) may wait for bytes before aborting the
          request with [`Ended "read timeout"], 30 by default. Over HTTP/1.1,
          also the time that the rest of a body may take to come once the
          response is over, before the connection closes. [infinity] disables
          this timeout. *)
  write_timeout : float;
      (** Seconds each write to a client socket may take before failing the
          connection, 30 by default. Over HTTP/2, also the time that a response
          may wait for the client to open its window: it starts again each time
          the client lets some of the response through, and past it, the stream
          is reset. [infinity] disables this timeout. *)
}

val default_config : config

val ticket_cache :
  ?max_tickets:int ->
  ?lifetime:int32 ->
  now:(unit -> float) ->
  unit ->
  Tls.Config.ticket_cache
(** [ticket_cache ~now ()] builds a bounded, expiring TLS 1.3 ticket cache
    for [Tls.Config.server ~ticket_cache]. At most [max_tickets] entries
    (1024 by default) are retained in FIFO order, each valid for [lifetime]
    seconds (3600 by default, at most 604800 per RFC 8446 §4.6.1). ocaml-tls
    enforces [lifetime] against [timestamp], and expired entries are also
    pruned whenever a new ticket is granted. [lookup] is non-destructive so
    ocaml-tls's handshake state machine can query it twice per [ClientHello].
    [now] supplies a monotonic clock in seconds. Not safe for concurrent use
    across domains.

    {!Make.create} automatically attaches one of these caches to [tls] when
    [tls] has no [ticket_cache] of its own; pass an explicit [~ticket_cache]
    to [Tls.Config.server] to customize or disable resumption.

    Raises [Invalid_argument] if [max_tickets < 1], or if [lifetime <= 0l]
    or [lifetime > 604800l]. *)

(** {1 Errors} *)

type error =
  [ `Ended of string
    (** The request ended before its body did: the client left, or the
        connection failed. *)
  | `Too_large  (** {!S.Body.to_string}'s [max] was passed. *) ]

val error_to_string : error -> string

type encoder_stream = {
  feed : string -> string option;
      (** Feeds a chunk of uncompressed bytes. Must return all of its compressed
          bytes, flushed: a client that receives them can decompress the whole
          chunk. The stream may give nothing more for long, as one of
          server-sent events does. *)
  finish : unit -> string option;
      (** Flushes and finalizes the compressed stream, releasing resources. *)
  close : unit -> unit;
      (** Releases underlying resources early (e.g. if the stream fails).
          Must be idempotent. *)
}
(** A running incremental content-encoding compressor for {!S.compress} /
    {!S.compress_response}. Used by pluggable encodings such as [zstd]
    ([navette-zstd]). *)

type encoder = {
  encoding : string;
      (** HTTP content-coding token (case-insensitive), e.g. ["zstd"]. Must
          be a valid HTTP token and neither ["identity"] nor ["*"]. *)
  compress_string : string -> string;
      (** One-shot compression for {!S.String} bodies. *)
  create_stream : unit -> encoder_stream;
      (** Incremental compressor for {!S.Stream} bodies. *)
}
(** A pluggable [Content-Encoding] encoder passed to {!S.compress} or
    {!S.compress_response}. *)

(** {1 The server} *)

(** What every driver gives. *)
module type S = sig
  type 'a io

  type t
  (** A server: a handler, and its connections. *)

  (** A request's body. *)
  module Body : sig
    type t

    type slice = { buf : Bigstringaf.t; off : int; len : int }
    (** [len] bytes of [buf], from [off]. *)

    val next : t -> (string option, error) result io
    (** The next piece of the body, or [None] at its end. The connection
        waits while no piece is asked for. *)

    val next_slice : t -> (slice option, error) result io
    (** As {!next}, without the bigstring-to-string copy. The slice stays
        valid until the next call on this body. *)

    val abort : t -> unit
    (** Aborts the request and its response early: closes the connection
        over HTTP/1.1, or resets the stream over HTTP/2 (sending an empty
        500 header before the reset if no response has started yet). *)

    val to_string : ?max:int -> t -> (string, error) result io
    (** The rest of the body. With [max], a body longer than [max] bytes
        fails with [`Too_large]. *)

    val set_limit : t -> int -> unit
    (** Caps the total number of bytes that may be read from this body (across
        {!next}, {!next_slice}, and {!to_string}) at [max] bytes, failing with
        [`Too_large] once exceeded. Calling [set_limit] again only tightens the
        existing cap. Raises [Invalid_argument] if [max < 0]. *)

    val trailers : t -> (string * string) list
    (** The request's trailers, once its body has been read to its end
        (chunked trailers over HTTP/1.1, trailing [HEADERS] over HTTP/2).
        [[]] before the body has ended. *)
  end

  (** A connection handed over after [101 Switching Protocols], for a
      WebSocket for instance. It carries the bytes of the new protocol,
      both ways, as they are, until {!Upgraded.close} or until the upgrade callback
      returns. *)
  module Upgraded : sig
    type t

    val read : t -> (string option, error) result io
    (** The next bytes from the client, starting with those that came right
        after the upgrade request, or [None] once the client has closed the
        connection. The connection waits while no read is asked for. There
        is no timeout, not even [read_timeout] or [idle_timeout], since a
        session may stay quiet for long. A cancelled read leaves the
        connection open, and the bytes it was waiting for go to the next
        read. *)

    val read_slice : t -> (Body.slice option, error) result io
    (** As {!val-read}, without a copy, as {!Body.next_slice}. *)

    val write : t -> string -> (unit, error) result io
    (** Sends bytes, and returns once they are handed to the socket. Writes
        go out in the order they are made, from any number of fibers, and
        alongside a read in progress. *)

    val close : t -> unit
    (** Closes the connection at once. What was written and not sent yet is
        sent first, and over TLS, the TLS closing message goes last. *)

    (** {2 Time}

        For a protocol over the connection that needs timers, such as a
        WebSocket's closing handshake and its pings. They run in the
        server's scope. *)

    val with_timeout :
      t -> float -> (unit -> 'a io) -> [ `Ok of 'a | `Timeout ] io
    (** [with_timeout u d f] gives the result of [f ()] if it comes within
        [d] seconds, and [`Timeout] otherwise. [f ()] is not interrupted
        then: it goes on in the background, and its result is dropped. Use
        it for a write, and not for a read, which would then take the next
        bytes. Passing [infinity] waits without a
        timer, and [0.] returns [`Timeout] at once. Raises
        [Invalid_argument] if [d] is [nan], negative, or finite and
        [>= 1e9]. *)

    val timer : t -> float -> (unit -> unit) -> unit -> unit
    (** [timer u d f] calls [f ()] in [d] seconds, unless the function it
        returns is called first. [f] must not block or raise. *)

    val spawn : t -> (unit -> unit io) -> unit
    (** [spawn u f] runs [f ()] in the background. If it raises, the
        exception is dropped. With Eio, it ends with the server's switch at
        the latest. *)
  end

  (** A response's body. *)
  type body =
    | Empty
    | String of string
    | Stream of {
        length : int64 option;
        next : unit -> string option io;
        release : unit -> unit;
      }
        (** [next] gives the body's pieces, then [None]. The server asks for
            the next piece once the last one is written to the socket.
            Without [length], the body is sent chunked over HTTP/1.1.

            The server calls [release] once, however the stream ends: after
            its last piece, when [next] fails, when the client leaves or the
            connection closes, or when the body is not sent at all (a
            response to [HEAD], a bodiless status, a [304] from a
            middleware). That is where to close a file or a database cursor
            that the stream reads. [release] may come while a call to [next]
            is still waiting, when the client has left: it should then make
            [next] return, as the server no longer waits for it. An exception
            from [release] goes to [on_error]. Build one with {!stream}. *)
    | Upgrade of (Upgraded.t -> unit io)
        (** HTTP/1.1 only, with status [101] (see {!upgrade}). Once the [101
            Switching Protocols] response is handed to the socket, the
            callback receives the raw connection; the connection closes when
            the callback returns or raises. *)

  type request = {
    meth : Navette_kit.Method.t;
    target : string;
        (** The path and the query, as the client sent them; [*] for an
            [OPTIONS] request about the server itself, and the host and the
            port for [CONNECT] (over HTTP/2, its [:authority]). A target in
            absolute form, as a client sends it to a proxy, comes as its path
            and query, and its host replaces [Host] (RFC 9112 §3.2.2). *)
    headers : (string * string) list;
        (** As the client sent them: HTTP/1.1 preserves the case, while
            HTTP/2 lowercases names. Use {!Navette_kit.Headers.get} to look
            up headers without regard to case. *)
    body : Body.t;
    protocol : protocol;
    https : bool;  (** Whether the connection is over TLS. *)
  }

  type response = {
    status : int;
    headers : (string * string) list;
        (** Sent as they are, but for [Content-Length] and
            [Transfer-Encoding], which the server sets from the body. *)
    body : body;
    trailers : unit -> (string * string) list io;
        (** Called once a body has been sent: headers sent after the body,
            such as gRPC's [grpc-status]. Sent as trailing [HEADERS] over
            HTTP/2 and as a chunked trailer section over HTTP/1.1 (which
            switches the response to [Transfer-Encoding: chunked]); not
            called for [HEAD], bodiless statuses, or HTTP/1.0. *)
  }

  val response :
    ?headers:(string * string) list ->
    ?trailers:(unit -> (string * string) list io) ->
    int ->
    body ->
    response
  (** [response status body], without trailers by default. *)

  val stream :
    ?length:int64 ->
    ?release:(unit -> unit) ->
    (unit -> string option io) ->
    body
  (** [stream ?length ?release next] is [Stream { length; next; release }].
      By default, the length is unknown and [release] does nothing. *)

  val upgrade :
    ?headers:(string * string) list ->
    protocol:string ->
    (Upgraded.t -> unit io) ->
    response
  (** [upgrade ?headers ~protocol f] builds a [101 Switching Protocols]
      response that switches an HTTP/1.1 connection to [protocol] (for
      example ["websocket"]) and runs [f] on the upgraded connection.
      [Connection: Upgrade] and [Upgrade: <protocol>] are set, replacing any
      existing [Connection] or [Upgrade] headers in [headers]. The request
      must be HTTP/1.1, and any request body must have been read to its end
      before upgrading. Raises [Invalid_argument] if [protocol] is not a
      valid RFC 9110 protocol token ([name] or [name/version]). *)

  type handler = request -> response io

  val compress_response :
    ?level:int ->
    ?min_size:int ->
    ?encoders:encoder list ->
    request ->
    response ->
    response
  (** [compress_response ?level ?min_size ?encoders req resp] compresses
      [resp] with the best encoding accepted by [req]'s [Accept-Encoding]
      header — preferring any custom [encoders] (such as [zstd] from
      [navette-zstd]) in list order, then built-in [gzip], then [deflate] on
      equal quality — updating [Content-Encoding], merging
      [Vary: Accept-Encoding], and weakening any strong [ETag] to [W/...].

      Responses with [Empty] or [Upgrade] bodies, [1xx]/[204]/[206]/[304]
      statuses,
      an existing [Content-Encoding] or [Content-Range] header,
      [Cache-Control: no-transform], or bodies shorter than [min_size] bytes
      (256 by default) are returned unchanged. Eligible responses whose
      client did not accept any offered encoding keep their body and receive
      [Vary: Accept-Encoding]. [Stream] responses are compressed
      incrementally without buffering the whole body, and each piece is
      flushed, so that the client gets it at once. This costs a few bytes for
      each: give pieces of some kilobytes when nothing waits for them. [level] defaults to 6
      (for built-in gzip/deflate; must be in [1..9], and [min_size] must be
      non-negative, or [Invalid_argument] is raised). *)

  val compress :
    ?level:int -> ?min_size:int -> ?encoders:encoder list -> handler -> handler
  (** [compress ?level ?min_size ?encoders handler] wraps [handler] with
      {!compress_response}. *)

  val connections : t -> int
  (** The connections being served. *)

  val drain : ?timeout:float -> t -> unit io
  (** Stops accepting new connections and waits for active requests to
      finish. Idle connections close immediately; over HTTP/2, active
      connections send [GOAWAY(NO_ERROR)], refuse new streams with
      [REFUSED_STREAM], and close once active streams finish; over HTTP/1.1,
      active responses that have not yet started include [Connection: close]
      and connections close once the current response finishes. If
      connections remain after [timeout] seconds (30 by default; [infinity]
      waits without limit; [0.] closes immediately), calls {!val-close}. Raises
      [Invalid_argument] if [timeout] is negative or [nan]. *)

  val close : t -> unit
  (** Closes the connections at once, and those that come after. The
      requests in progress end, as if their clients had left. *)

  (** Concurrency primitives of this driver, for higher-level layers such as
      [Httpd_router]. *)
  module Io : sig
    val return : 'a -> 'a io
    val bind : 'a io -> ('a -> 'b io) -> 'b io
    val map : ('a -> 'b) -> 'a io -> 'b io
    val fail : exn -> 'a io
    val catch : (unit -> 'a io) -> (exn -> 'a io) -> 'a io
    val protect : (unit -> 'a io) -> finally:(unit -> unit) -> 'a io

    val now : unit -> float
    (** Monotonic clock in seconds. *)
  end
end

(** {1 Writing your own driver} *)

module type RUNNER = Navette_wire.Runner.S
(** Promises, tasks, timers and sockets, as httpc's drivers give them. *)

(** The server, over a driver's runner. *)
module Make (R : RUNNER) : sig
  include S with type 'a io = 'a R.io

  val create :
    ?tls:Tls.Config.server ->
    ?config:config ->
    ?on_error:(exn -> unit) ->
    R.scope ->
    handler ->
    t
  (** A server that runs [handler] for each request, in [scope]. With
      [tls], its connections are over TLS: list ["h2"] in its
      [alpn_protocols] for HTTP/2. [on_error], if given, is called when a
      handler or response stream raises. Raises [Invalid_argument] if
      [config.protocols] is empty, [config.max_concurrent_streams] is
      negative or exceeds [Int32.max_int], [config.stream_window] or
      [config.connection_window] is less than 65535 or exceeds
      [Int32.max_int], [config.max_connections] is
      less than 1, or any timeout is non-positive or [nan]. *)

  val serve : t -> R.socket -> unit R.io
  (** Serves a connection that the driver accepted, until it closes, and
      then closes the socket. It does not fail. *)

  val serve_tls :
    ?started:float -> t -> protocol:protocol -> R.socket -> unit R.io
  (** Serves a connection whose TLS handshake was already performed by the
      driver (such as with OpenSSL), with the negotiated [protocol]. The
      socket reads and writes bytes in clear, and {!S.request}'s [https] is
      [true]. [started] is when the handshake started, by [R.now]: the
      handshake and the first request's head then share [header_timeout],
      which the driver gives the handshake alone too. By default, the head
      has it all. Raises [Invalid_argument] if [t] was created with [~tls],
      or if [protocol] is not in [config.protocols]. *)
end
