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
    length over HTTP/1.1. Over HTTP/2, the headers that HTTP/2 does not
    allow, such as [Connection], are left out, and names go in lowercase.
    The response to a HEAD request has the headers of the body, which is
    not sent. An HTTP/2 request's [:authority] is given as its [Host]
    header, when it has none.

    A handler that raises gets a [500] response with an empty body. A
    response's stream that raises ends the response: over HTTP/1.1, that
    closes the connection, and over HTTP/2, it resets the stream.

    {1 Clients that leave}

    A client may leave in the middle of a request: it closes the
    connection, or resets the request's stream over HTTP/2. A read of the
    request's body then fails with [`Ended], and the server stops asking
    the response's stream for more.

    {1 Not yet}

    The server does not limit yet how long a request's head, TLS handshake,
    or body read/write may take, how many connections may be open at once,
    or how long a connection may stay idle; nor does it limit the rate of
    HTTP/2's resets, PINGs and SETTINGS. [close] closes the connections at
    once, without letting the requests in progress end. Over HTTP/1.1,
    response trailers are dropped, and there is no [Upgrade] or
    [Expect: 100-continue] yet. *)

(** {1 Configuration} *)

type protocol = [ `Http1 | `Http2 ]

type config = {
  protocols : protocol list;
      (** The protocols that clients may speak, both by default. Without
          [`Http2], ALPN never chooses it, and a client that speaks it in
          clear fails. Without [`Http1], a client in clear must speak
          HTTP/2, and over TLS, ALPN must choose it. *)
  max_concurrent_streams : int;
      (** HTTP/2: the requests that a connection carries at once, 100 by
          default. *)
  stream_window : int;
      (** HTTP/2: the bytes of a request's body that a client may send
          before the handler reads them, 1 MiB by default. *)
}

val default_config : config

(** {1 Errors} *)

type error =
  [ `Ended of string
    (** The request ended before its body did: the client left, or the
        connection failed. *)
  | `Too_large  (** {!S.Body.to_string}'s [max] was passed. *) ]

val error_to_string : error -> string

(** {1 The server} *)

(** What every driver gives. *)
module type S = sig
  type 'a io

  type t
  (** A server: a handler, and its connections. *)

  (** A response's body. *)
  type body =
    | Empty
    | String of string
    | Stream of { length : int64 option; next : unit -> string option io }
        (** [next] gives the body's pieces, then [None]. The server asks for
            the next piece once the last one is written to the socket.
            Without [length], the body is sent chunked over HTTP/1.1. *)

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

    val trailers : t -> (string * string) list
    (** The request's trailers, once its body has been read to its end:
        over HTTP/1.1, those of a chunked body. [[]] before, and over
        HTTP/2 for now. *)
  end

  type request = {
    meth : Navette_kit.Method.t;
    target : string;  (** The path and the query, as the client sent them. *)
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
            such as gRPC's [grpc-status]. Over HTTP/2 only (including for
            [Empty] and [String] bodies when provided); not called over
            HTTP/1.1. *)
  }

  val response :
    ?headers:(string * string) list ->
    ?trailers:(unit -> (string * string) list io) ->
    int ->
    body ->
    response
  (** [response status body], without trailers by default. *)

  type handler = request -> response io

  val connections : t -> int
  (** The connections being served. *)

  val close : t -> unit
  (** Closes the connections at once, and those that come after. The
      requests in progress end, as if their clients had left. *)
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
      negative or exceeds [Int32.max_int], or [config.stream_window] is
      less than 65535 or exceeds [Int32.max_int]. *)

  val serve : t -> R.socket -> unit R.io
  (** Serves a connection that the driver accepted, until it closes, and
      then closes the socket. It does not fail. *)

  val serve_tls : t -> protocol:protocol -> R.socket -> unit R.io
  (** Serves a connection whose TLS handshake was already performed by the
      driver (such as with OpenSSL), with the negotiated [protocol]. The
      socket reads and writes bytes in clear, and {!S.request}'s [https] is
      [true]. Raises [Invalid_argument] if [t] was created with [~tls], or
      if [protocol] is not in [config.protocols]. *)
end
