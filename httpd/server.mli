(** Requests, responses and the server, shared by every driver.

    You run a server through a driver: [Httpd_eio], [Httpd_lwt] or
    [Httpd_async], or [Httpd_eio_ssl] and [Httpd_lwt_ssl] for OpenSSL. Each
    driver includes the signature {!S}, documented here, and adds its own
    [create], [serve] and [listen].

    You write a {!S.handler}, a function that takes a request and returns a
    response. The server calls it for each request.

    {1 Protocols}

    Over TLS, the client and the server choose the protocol while the
    connection opens, with a TLS extension called ALPN. They use HTTP/2 if the
    client offers ["h2"] and the server accepts it, and HTTP/1.1 otherwise.

    Without TLS, the first bytes from the client decide. If they are the fixed
    text that starts every HTTP/2 connection, the server uses HTTP/2, as
    gRPC's clients expect (RFC 9113 §3.3, "prior knowledge"). Otherwise it uses
    HTTP/1.1.

    The [protocols] field of {!config} can turn off one of the two.

    {1 Requests and responses}

    The handler can read the request's body while it arrives, and the server
    can send the response's body while the handler produces it. The faster side
    waits for the slower one:

    - If the handler does not read the request's body, the client has to stop
      sending: over HTTP/1.1 when the socket's buffers are full, and over
      HTTP/2 after [stream_window] bytes.
    - If the client does not read the response, the server stops asking the
      handler for more of it.

    The server sets the headers that give the length of the response's body.
    It sends [Content-Length] when the length is known. Over HTTP/1.1, it sends
    [Transfer-Encoding: chunked] for a stream of unknown length. HTTP/1.0 does
    not have chunks, so the server then marks the end of the body by closing
    the connection.

    Some details:

    - The response to a HEAD request has the same headers as with GET, and the
      server does not send its body.
    - In an HTTP/2 response, header names are sent in lowercase, and the
      headers that HTTP/2 does not allow, such as [Connection], are left out.
    - In an HTTP/2 request, the host is in a field called [:authority]. The
      handler gets it as the [Host] header, if the request has none. If the
      client split its cookies between several [Cookie] headers, the handler
      gets a single one.
    - For a request with [Expect: 100-continue], the server sends
      [100 Continue] when the handler starts to read the body. If the handler
      responds without reading the body, the server does not send
      [100 Continue]. It then closes the connection over HTTP/1.1, and resets
      the stream over HTTP/2. HTTP/1.0 clients never get [100 Continue]. Any
      other value of [Expect] gets a [417 Expectation Failed], without a call
      to the handler.

    {1 Requests that the server refuses}

    These requests get a [400] response, and do not reach the handler:

    - the method is not a valid token;
    - the target is not in one of the forms that RFC 9112 §3.2 allows: a path
      that starts with [/]; [*], only for [OPTIONS]; a host and a port, only
      for [CONNECT]; or, over HTTP/1.1, an [http] or [https] URL without a
      user;
    - the target contains [#], or a character that is not visible ASCII;
    - [Host] or [:authority] contains a user, a path or a query ([@], [/] or
      [?]);
    - over HTTP/2, [Host] and [:authority] are different.

    Over HTTP/1.1, a version other than 1.x gets a [505] response, and the
    connection closes after a [400] or a [505].

    Over HTTP/1.1, the connection also closes after the response to a request
    that has both [Transfer-Encoding] and [Content-Length] (RFC 9112 §6.1), and
    after the response to a [CONNECT] request, unless the handler upgrades the
    connection. In both cases, the bytes that follow may not be a request.

    {1 Errors in the handler}

    If the handler raises an exception, the client gets a [500] response with
    an empty body. The same happens if the handler returns a status from [100]
    to [199]: the server sends [100 Continue] itself, and {!S.upgrade} is the
    way to send a [101].

    If the stream of a response raises an exception, the response is cut short.
    Over HTTP/1.1, the connection closes. Over HTTP/2, the stream is reset.

    {1 Clients that leave}

    A client may leave in the middle of a request, by closing the connection,
    or by resetting the request's stream over HTTP/2. If the handler is reading
    the request's body, the read fails with [`Closed]. If the server is sending
    a stream, it stops, and calls the stream's [release] function, even while a
    call to [next] is in progress (see {!S.type-body}). A handler that does
    neither, because it waits for something else before it answers, can use
    {!S.watch_client}.

    A client may also close only its sending side, once it has sent its
    requests, and still read the responses. The server cannot tell such a
    client from one that has left, unless it writes to it. So after the client
    has closed its sending side, the server waits at most one second (or
    [read_timeout], if it is shorter) for each piece of the response's stream.
    If no piece comes in that time, the request ends as if the client had left,
    and the connection closes. A stream that always has data ready, such as a
    file's, is sent in full.

    Some clients disappear without closing anything, such as a laptop that goes
    to sleep. The server only notices when it writes to them. So a stream that
    can stay quiet for a long time should send something every few seconds. For
    server-sent events, this can be a comment. Otherwise, a client that has
    gone keeps its connection.

    {1:logs Secrets in debug logs}

    httpd writes no logs, but ocaml-tls does, with the [Logs] library. At
    the [Debug] level, its source ["tls.tracing"] writes everything that TLS
    protects: requests and responses with their tokens, passwords and bodies,
    and secrets of the TLS connection itself. A program that turns on [Debug]
    for every source, with [Logs.set_level], would write them too.

    So httpd puts this source back to the [Info] level before it uses
    ocaml-tls, each time. This is for the whole program: its other uses of
    ocaml-tls do not write these messages either, except between a call to
    [Logs.set_level] and the next time that httpd uses ocaml-tls. To see them,
    set [tls_tracing] in {!config}, for all the clients and the servers of the
    program: one without it turns them off for all.

    {1 Limits on what a client can use}

    {2 HTTP/2 control frames}

    Over HTTP/2, the server limits how fast a connection may send these:

    - resets of streams ([RST_STREAM]), including the resets that the server
      sends because of the client's errors: [max_resets] of {!config} sets this
      limit;
    - control frames: [PING], [SETTINGS], [PRIORITY], empty [DATA] frames
      without [END_STREAM], and [CONTINUATION] frames without [END_HEADERS].

    A client that goes over these limits gets a [GOAWAY] frame with
    [ENHANCE_YOUR_CALM], and is disconnected. When the server resets a stream,
    for instance because the handler responded without reading an upload, some
    [DATA] may already be on its way. It does not count, up to the size of the
    stream's window.

    The handler of a request keeps running after the client resets the stream.
    At most [max_concurrent_streams] handlers run at once for a connection, and
    further requests wait until one of them ends.

    {2 Size of the headers}

    [max_target] and [max_headers] of {!config} limit the target and the headers
    of a request. Past them, the server answers 414 or 431 itself, and
    [on_refused] is told.

    The number of headers has no limit of its own. {!Navette_kit.Headers.get}
    searches the whole list, so a handler that looks up many names in a request
    with thousands of headers takes longer.

    {2 Memory}

    By default, a request's body can have any size, and {!S.Body.to_string}
    without [max] reads all of it into memory. To set a limit, give [max], call
    {!S.Body.set_limit}, or use [Middleware.max_body_size] from [Httpd_router].

    The server also limits the data that it holds until a handler reads it.
    Over HTTP/1.1, the limit is the size of the socket's buffers. Over HTTP/2,
    it is [stream_window] for a request and [connection_window] for a
    connection. The latter is 4 MiB by default, which makes 4 GiB for
    [max_connections] connections.

    If a client does not read its responses, the server stops reading from it
    once 256 KiB of output are waiting.

    {2 What the server does not limit}

    The timeouts apply to each step, not to a whole request, so a hostile client
    can make a request last. For instance, [write_timeout] applies to each
    write, and over HTTP/2 it starts again each time the client accepts more of
    the response. A client that accepts a few kilobytes every half minute can
    keep a large response in progress for days, with its connection and
    everything that the handler holds for it. [min_data_rate] sets a least
    speed, which is off by default. There is no limit on the total time of a
    response. If you need one, end the stream from the handler after some time.

    [max_connections] limits the total number of connections, but one client can
    take them all. A connection that sends nothing stays open for
    [header_timeout], 10 seconds by default, unless the server needs its place
    for another (see [max_connections]). But a client that keeps enough requests
    in progress leaves no room for the others. If your server is open to the
    Internet, put a proxy in front of it, or limit the number of connections
    from each address, with [on_connection] (see {!Make.create}).

    {1 How connections close}

    The server may close a connection while the client is still sending, for
    instance the rest of a body that the handler did not want. If it closed the
    socket at once, the client could lose the response. So the server first
    closes its sending side, then reads and ignores what the client sends. It
    closes the socket when the first of these happens:

    - the client closes its side;
    - the client has sent nothing for 5 seconds (1 second over HTTP/2);
    - 30 seconds have passed, or [read_timeout] if it is shorter.

    Until then, the connection counts in {!S.connections}, and {!S.drain} waits
    for it. {!S.close} does not wait.

    {1 Protocol upgrades}

    Over HTTP/1.1, a handler can switch the connection to another protocol,
    such as WebSocket, by returning {!S.upgrade}. The server sends
    [101 Switching Protocols], then gives the connection ({!S.Upgraded.t}) to a
    function that can read and write at the same time.

    {1 Trailers}

    Trailers are headers sent after the body. A handler gives them to
    {!S.val-response}. Over HTTP/1.1, they require chunks, so the response is
    sent with [Transfer-Encoding: chunked]. HTTP/1.0 does not have trailers, and
    the server does not send them. *)

(** {1 Configuration} *)

type protocol = [ `Http1 | `Http2 ]

(** Whether a proxy in front of the server runs TLS with the clients, and
    forwards their requests, usually unencrypted. It is the [tls_proxy] field of
    {!config}, and decides the [https] field of {!S.type-request}. *)
type tls_proxy =
  | No_tls_proxy
      (** There is none: [https] says whether the connection is over TLS. This
          is the default. *)
  | Https_only
      (** All the requests come from a proxy that accepts only https: [https] is
          always [true]. *)
  | Proto_header of string
      (** The proxy gives the scheme that the client used in this header,
          usually ["X-Forwarded-Proto"]. [https] is [true] if the header is
          there and all its values are [https], or [wss], which some proxies
          write for WebSockets.

          {b Security.} The proxy must set this header on every request, and
          replace the one that a client may send. Otherwise, a client can claim
          that its request came over TLS. *)

type config = {
  protocols : protocol list;
      (** The protocols that clients may use, both by default. Over TLS, the
          server offers no other. A client that cannot use any of them is
          disconnected. *)
  max_concurrent_streams : int;
      (** HTTP/2: the most requests in progress on a connection, and the most
          handlers running at once for it. 100 by default. *)
  max_resets : int;
      (** HTTP/2: how many streams a client may reset at once on a connection,
          1000 by default. This allowance comes back in 5 seconds, so a client
          can go on with a fifth of it each second. Past that, the server cuts
          the connection, and all its requests with it.

          A client resets a stream when it cancels a request. A proxy that sends
          the requests of many users on one connection may need more. Resets
          cost little here, since [max_concurrent_streams] also counts the
          handlers whose request was reset. [max_int] sets no limit. *)
  stream_window : int;
      (** HTTP/2: how many bytes of a request's body a client may send before
          the handler reads them. 1 MiB by default. *)
  connection_window : int;
      (** HTTP/2: how many bytes of bodies a client may send on a connection,
          for all its requests together, before the handlers read them. 4 MiB
          by default, which is four times [stream_window], so that one upload
          can still use its whole window while a few handlers are not reading.

          This limits the memory that unread bodies can use: this number of
          bytes for each connection, and [max_connections] times as much for
          the server, which is 4 GiB by default.

          If unread bodies take up most of the window, a handler that reads
          can be left waiting for bytes that the client is not allowed to
          send. After [read_timeout], the server then ends some of the
          requests whose handler has not read its body for [read_timeout],
          starting with the one that holds the most bytes. It stops once the
          free part of the window reaches [stream_window] and 1 MiB (or half of
          [connection_window], if that is less than 1 MiB). The handler that
          was reading then waits again. If [read_timeout] is [infinity], the
          server does not end these requests. *)
  max_connections : int;
      (** The most connections open at once, 1024 by default. Past that, the
          [listen] function of the drivers stops accepting: it holds one more
          connection, and the others wait in the system's queue. To make room,
          the server closes the connection that has waited for a request for the
          longest, among those that have waited for one second or more, or whose
          TLS handshake has lasted as long. If all are busy, the new ones wait.

          [serve], which gets a connection that the program accepted, closes it
          at once if there is no room.

          A server created with a {!Pool} has the limit of the pool instead, and
          ignores this one. *)
  max_target : int;
      (** The longest target of a request, in bytes: 32 KiB by default. Past
          that, the server answers 414 without calling the handler. *)
  max_headers : int;
      (** The largest headers of a request, in bytes: 256 KiB by default, and
          from 1 KiB to 1 MiB. Past that, the server answers 431 without calling
          the handler. Over HTTP/1.1, this counts the request's line too, and
          the connection then closes. Over HTTP/2, it counts what the headers
          take once decompressed, and 32 bytes more for each, as the protocol
          does (RFC 9113 §6.5.2). *)
  header_timeout : float;
      (** Seconds that a client has to complete the TLS handshake and send the
          headers of its first request, together. For the next requests, this is
          the time to send the headers, counted from their first byte. 10 by
          default. [infinity] turns the limit off. *)
  idle_timeout : float;
      (** Seconds that a connection without a request in progress stays open,
          waiting for the next one. 60 by default. [infinity] turns the limit
          off. *)
  read_timeout : float;
      (** Seconds that each read of a request's body ({!S.Body.next},
          {!S.Body.next_slice}) may wait for bytes. After that, the request
          ends, and the read fails with [`Timeout]. Over HTTP/1.1,
          this is also how long the server waits for the rest of a body once the
          response is complete, before it closes the connection. 30 by default.
          [infinity] turns the limit off. *)
  write_timeout : float;
      (** Seconds that each write to a client's socket may take, for 64 KiB at
          most: a large response is written in several times. After that, the
          connection fails. Over HTTP/2, this is also how long a response may
          wait until the client accepts more data. The time starts again
          whenever the client accepts some, and when it runs out, the stream is
          reset. 30 by default. [infinity] turns the limit off. *)
  min_data_rate : int;
      (** The least speed of a client, in bytes per second, for the bodies of
          requests and for responses. [0] by default, which sets no limit.

          Only the time that the server waits for the client counts: a handler,
          or the stream of a response, may take as long as it wants. A client
          has an allowance, which is [read_timeout] for the body of a request,
          and [write_timeout] for what it receives. It goes down as the server
          waits, and up, to its first value at most, by one second for each
          [min_data_rate] bytes that go through. Once it is used up, the request
          ends as if the timeout had passed. This is checked as bytes come or
          go, so a client can last for one more timeout. If a timeout is
          [infinity], there is no limit on that side.

          A client that sends or accepts a few bytes at a time, just before each
          timeout, can hold its request for days otherwise. But a body that is
          slow on purpose, such as the messages of a gRPC stream, counts as
          slow too. *)
  tls_proxy : tls_proxy;
      (** Whether a proxy in front of the server runs TLS with the clients.
          [No_tls_proxy] by default. If there is one, clients must not be able
          to reach the server without going through it, since the server
          believes what the proxy says. *)
  tls_tracing : bool;
      (** Lets ocaml-tls write everything that TLS protects, passwords and
          cookies included, to the program's debug logs. [false] by default:
          see {{!Httpd.Server.section-logs}Secrets in debug logs}. It has no
          effect with OpenSSL. *)
}

val default_config : config
(** The default configuration. To change a setting, start from it:
    [{ default_config with max_connections = 100 }]. Later versions may add
    fields. *)

val ticket_cache :
  ?max_tickets:int ->
  ?lifetime:int32 ->
  now:(unit -> float) ->
  unit ->
  Tls.Config.ticket_cache
(** A cache of TLS 1.3 tickets, for [Tls.Config.server ~ticket_cache]. A client
    that has already connected can use its ticket to open a new connection with
    less work for both sides.

    The cache holds at most [max_tickets] tickets (1024 by default), and removes
    the oldest ones first. A ticket is valid for [lifetime] seconds: 3600 by
    default, and at most 604800, a week, as RFC 8446 §4.6.1 requires. [now]
    gives the time in seconds, from a clock that never goes back. A cache must
    not be used from several domains at once.

    If the TLS configuration given to a driver's [create] has no cache, the
    server adds one with the default settings. To change them, give your own
    [~ticket_cache] to [Tls.Config.server].

    Raises [Invalid_argument] if [max_tickets < 1], or if [lifetime <= 0l]
    or [lifetime > 604800l]. *)

(** {1 Errors} *)

type error =
  [ `Timeout
    (** The client was too slow: [read_timeout], [write_timeout] or
        [header_timeout] passed. *)
  | `Closed of string
    (** The request ended before all of its body arrived, for another reason:
        the client left, the connection failed, or the program closed it. The
        text says which. *)
  | `Too_large of int
    (** The body is larger than the limit given to {!S.Body.to_string} or
        {!S.Body.set_limit}, in bytes. *)
  ]
(** Why a request's body could not be read to its end, or a response could not
    be sent. Later versions may add cases, so a match on it should end with a
    case for the others. *)

val error_to_string : error -> string

(** What the server turned away itself, without calling the handler. Later
    versions may add cases, and fields to these: end a match on it with a case
    for the others, and each pattern with [; _]. *)
type refusal =
  | Refused_request of {
      status : int;  (** The status of the server's response. *)
      meth : string option;
      target : string option;
    }
      (** A request that is not valid, or whose [Expect] header the server does
          not support. The method and the target are [None] if the server could
          not read them. They are as the client sent them: escape them before you
          write them to a log. *)
  | Refused_connection of string
      (** The server closed the connection because of what the client sent: the
          TLS handshake failed, a request's headers were too large, or there
          were too many HTTP/2 control frames, for instance. The text says
          why. *)
  | Slow_client of {
      during : [ `Handshake | `Headers | `Body | `Response ];
      meth : string option;
      target : string option;
    }
      (** The server gave up on a client that was too slow: one of the timeouts
          of {!config} passed, or the client went under [min_data_rate]. It was
          waiting for the TLS handshake, the headers of a request, a piece of
          its body that the handler asked for, or for the client to take the
          response. The method and the target are those of the request, if the
          server knows which.

          A client that sent nothing of a request is not one of these, except
          during the handshake: browsers open connections that they may not use.
          Nor is a connection closed to make room for another. *)

type refused_request = {
  peer : Unix.sockaddr option;  (** The address at the other end, if known. *)
  status : int;  (** The status of the response: 400, 414, 417, 431 or 505. *)
  meth : string option;
  target : string option;
      (** [None] if the server could not read them, or if the target is too
          long. They are as the client sent them: escape them before you write
          them in a page. *)
}
(** A request that the server refuses, for the [refusal_page] of
    {!Make.create}. Later versions may add fields. *)

type sent = {
  status : int;
      (** That of the handler's response, or 500 if it failed. If the request had
          ended before the response, as when a read of its body timed out, the
          response did not go, and [complete] is [false]: over HTTP/2, the
          client got a 500 or a reset instead. *)
  bytes : int;
      (** The bytes of the body that the system took, compressed if the server
          compressed them. Neither the headers nor what HTTP adds around the
          body count. If the response was cut, some of the last ones may be
          missing from the count. *)
  complete : bool;
      (** Whether all of the response went. It can still be lost on its way:
          only an answer of the client's could tell. For a stream, it is [false]
          until the stream has said that it is over, even if all the bytes of
          its length went. *)
}
(** What became of a response. Later versions may add fields. *)

type encoder_stream = {
  feed : string -> string option;
      (** Compresses a piece of the body. The result must be complete: the
          client must be able to decompress the whole piece without waiting for
          the next one, which may come much later, for instance with server-sent
          events. *)
  finish : unit -> string option;
      (** Ends the compressed stream, returns its last bytes, and frees its
          resources. *)
  close : unit -> unit;
      (** Frees the resources before the end, for instance if the stream fails.
          It may be called several times. *)
}
(** The compression of one body, piece by piece. *)

type encoder = {
  encoding : string;
      (** The name of the encoding in HTTP headers, such as ["zstd"], in any
          case. It must be a valid HTTP token, other than ["identity"] and
          ["*"]. *)
  compress_string : string -> string;
      (** Compresses a whole body, for {!S.String}. *)
  create_stream : unit -> encoder_stream;
      (** Starts the compression of a {!S.Stream} body. *)
}
(** A compression format to add to gzip and deflate, for {!S.compress} and
    {!S.compress_response}. [navette-zstd] provides one for Zstandard. *)

(** {1 Data attached to a request} *)

(** Values that a middleware leaves in a request for the handler, such as the
    user that it identified. Each value has a key, made once for the program:

    {[
      let user : user Httpd.Server.Context.key = Httpd.Server.Context.key ()

      (* In the middleware: *)
      handler { req with context = Httpd.Server.Context.add user u req.context }

      (* In the handler: *)
      match Httpd.Server.Context.find user req.context with ...
    ]} *)
module Context : sig
  type t

  type 'a key
  (** A key for values of type ['a]. Only the code that has the key can read or
      replace its value. *)

  val key : unit -> 'a key
  (** A new key, different from all the others. *)

  val empty : t
  val find : 'a key -> t -> 'a option

  val add : 'a key -> 'a -> t -> t
  (** Adds a value, in place of the one that the key had, if any. *)
end

(** What to do with a connection, which [on_connection] says. For instance, at
    most 10 connections for each address:

    {[
      let counts = Hashtbl.create 100

      let on_connection = function
        | Some (Unix.ADDR_INET (address, _)) ->
            let count () =
              Option.value (Hashtbl.find_opt counts address) ~default:0
            in
            if count () >= 10 then Httpd.Server.Refuse
            else (
              Hashtbl.replace counts address (count () + 1);
              Httpd.Server.admit ()
                ~on_close:(fun () ->
                  if count () > 1 then
                    Hashtbl.replace counts address (count () - 1)
                  else Hashtbl.remove counts address))
        | _ -> Httpd.Server.admit ()
    ]}

    This counts each IPv6 address on its own, while one client often has all
    those that start with the same 64 bits. A server that listens on IPv6 should
    count these together, and an IPv4 address written as an IPv6 one
    ([::ffff:192.0.2.1]) as the IPv4 address. With the [ipaddr] library, use
    [client_of address] in place of [address] above:

    {[
      let client_of address =
        match Ipaddr_unix.of_inet_addr address with
        | Ipaddr.V4 _ as ip -> ip
        | Ipaddr.V6 ip -> (
            match Ipaddr.v4_of_v6 ip with
            | Some ip -> Ipaddr.V4 ip
            | None ->
                Ipaddr.V6
                  (Ipaddr.V6.Prefix.network (Ipaddr.V6.Prefix.make 64 ip)))
    ]} *)
type admission =
  | Refuse  (** Close it at once. *)
  | Admit of { context : Context.t; on_close : unit -> unit }
      (** Serve it. Each of its requests starts with [context]. [on_close] is
          called once, when it has closed, even if it was never served. *)

val admit : ?context:Context.t -> ?on_close:(unit -> unit) -> unit -> admission
(** [Admit], by default with an empty context and nothing to do at the end. *)

(** A limit on connections that several servers share, such as those of a
    program that listens on several ports with a certificate for each: it is the
    program that runs out of file descriptors. To make room, the pool closes the
    unused connection that has waited the longest among those of all the
    servers, as [max_connections] of {!config} explains.

    {[
      let pool = Httpd.Server.Pool.create ~max_connections:1000 () in
      let site1 = Httpd_lwt_ssl.create ~pool ~context:context1 handler in
      let site2 = Httpd_lwt_ssl.create ~pool ~context:context2 handler in
      ...
    ]}

    The limit is on the connections that are served, or in their TLS handshake.
    Once it is reached, the [listen] function of the drivers holds one more
    connection for each socket that it listens on, which [connections] does not
    count. If the limit comes from that on file descriptors, leave room for them,
    as well as for the sockets themselves and what the handlers open.

    The servers may come from different drivers for the same library, such as
    [Httpd_lwt] and [Httpd_lwt_ssl]. With Eio, they must all run in the same
    domain. *)
module Pool : sig
  type t

  val create : max_connections:int -> unit -> t
  (** Raises [Invalid_argument] if [max_connections] is smaller than 1. *)

  val connections : t -> int
  (** The connections of all the servers. *)

  val set_max_connections : t -> int -> unit
  (** Changes the limit at once. If it goes down, the connections in excess
      stay, and no other is accepted until there is room. Raises
      [Invalid_argument] if it is smaller than 1. *)
end

(** {1 The server} *)

(** What every driver gives. Later versions may add functions. *)
module type S = sig
  type 'a io

  type t
  (** A server: a handler, and its connections. *)

  (** A request's body. *)
  module Body : sig
    type t

    type slice = { buf : Bigstringaf.t; off : int; len : int }
    (** [len] bytes of [buf], from [off]. *)

    (** {2 Making a body}

        For a middleware that replaces a request's body, for instance to
        decompress it, and for the tests of a handler. *)

    val empty : t
    val of_string : string -> t

    val of_stream :
      ?abort:(unit -> unit) ->
      ?trailers:(unit -> (string * string) list) ->
      (unit -> (string option, error) result io) ->
      t
    (** [of_stream next] is a body whose pieces come from [next], until it gives
        [None] or an error.

        {!val-abort} calls [abort], unless the body has ended, and later reads
        fail. {!val-trailers} calls [trailers], once the body has been read to
        its end. By default, they do nothing and give [[]]: a middleware that
        reads from the request's own body passes that body's functions.

        {[
          let body =
            S.Body.of_stream
              ~abort:(fun () -> S.Body.abort req.body)
              ~trailers:(fun () -> S.Body.trailers req.body)
              (fun () -> ... S.Body.next req.body ...)
          in
          handler { req with body }
        ]} *)

    (** {2 Reading a body} *)

    val is_empty : t -> bool
    (** Whether the request came without a body, for a proxy that must not send
        one in its place, for instance. It does not wait, and reading the body
        does not change it. [false] does not say that there is something to read:
        over HTTP/2, or with chunks, a client can start a body and send nothing
        in it. A body made by {!of_stream} is never empty in this sense, and one
        made by {!of_string} is if the string is. *)

    val next : t -> (string option, error) result io
    (** The next piece of the body, or [None] at its end. The connection
        waits while no piece is asked for. *)

    val next_slice : t -> (slice option, error) result io
    (** Like {!next}, but does not copy the bytes to a string. The slice stays
        valid until the next call on this body. *)

    val abort : t -> unit
    (** Ends the request and its response at once. Over HTTP/1.1, this closes
        the connection. Over HTTP/2, it resets the stream, after an empty [500]
        response if none has started yet. *)

    val fold : t -> init:'a -> ('a -> string -> 'a io) -> ('a, error) result io
    (** [fold b ~init f] reads the rest of the body, and calls [f] on each
        piece, with the result of the previous call, or [init] for the first.
        It waits for [f] before it reads the next piece. If [f] raises an
        exception, [fold] raises it too, and the handler can still answer. *)

    val iter : t -> (string -> unit io) -> (unit, error) result io
    (** [iter b f] is like {!fold}, without a result to pass on. *)

    val to_string : ?max:int -> t -> (string, error) result io
    (** The rest of the body. With [max], a body longer than [max] bytes
        fails with [`Too_large]. *)

    val set_limit : t -> int -> unit
    (** [set_limit b max] limits the size of the body to [max] bytes in total,
        for {!next}, {!next_slice} and {!to_string} together. Past that, they
        fail with [`Too_large]. A second call can lower the limit, but not raise
        it. Raises [Invalid_argument] if [max < 0]. *)

    val trailers : t -> (string * string) list
    (** The request's trailers, the headers that a client may send after the
        body. This is [[]] until the body has been read to its end. *)
  end

  (** A connection that has switched to another protocol, such as WebSocket,
      after [101 Switching Protocols]. You read and write the bytes of the new
      protocol directly. The connection closes when you call {!Upgraded.close},
      or when the function given to {!upgrade} returns. *)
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
    (** Like {!val-read}, but does not copy the bytes, like
        {!Body.next_slice}. *)

    val write : t -> string -> (unit, error) result io
    (** Sends bytes, and returns once they are handed to the socket. Writes
        go out in the order they are made, from any number of fibers, and
        alongside a read in progress. *)

    val close : t -> unit
    (** Closes the connection at once. What was written and not sent yet is
        sent first, and over TLS, the TLS closing message goes last. *)

    (** {2 Time}

        Timers and background tasks, for protocols that need them. For instance,
        a WebSocket sends pings, and limits how long closing may take. *)

    val with_timeout :
      t -> float -> (unit -> 'a io) -> [ `Ok of 'a | `Timeout ] io
    (** [with_timeout u d f] runs [f ()] for at most [d] seconds, then cancels
        it and returns [`Timeout]. The bytes that a cancelled read was waiting
        for go to the next read. With Async, which cannot cancel, only the waits
        of [f ()] on the server stop. Passing [infinity] waits without a timer,
        and [0.] returns [`Timeout] at once. Raises [Invalid_argument] if [d] is
        [nan], negative, or finite and [>= 1e9]. *)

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
        (** A body sent piece by piece. Use {!val-stream} to build one.

            [next] returns the next piece, and [None] at the end. The server
            calls it once the previous piece is written to the socket. Over
            HTTP/1.1, a body without [length] is sent in chunks.

            The server calls [release] exactly once, when it no longer needs
            the stream. Use it to close what the stream reads from, such as a
            file or a database cursor. The server calls it:

            - after the last piece;
            - when [next] fails;
            - when the client leaves or the connection closes;
            - when the body is not sent at all: in the response to a [HEAD], for
              a status without a body, or when a middleware replaces the
              response with a [304].

            When the client leaves, the server may call [release] while a call
            to [next] is still waiting. The server no longer waits for that
            call, so [release] should make it return. If [release] raises an
            exception, it goes to [on_error]. *)
    | Upgrade of (Upgraded.t -> unit io)
        (** Switches the connection to another protocol. Use {!upgrade} to build
            one. HTTP/1.1 only, with status [101]. The function receives the
            connection once the response is written to the socket. The
            connection closes when the function returns or raises an
            exception. *)

  type request = {
    meth : Navette_kit.Method.t;
    target : string;
        (** The path and the query, as the client sent them. There are two
            special cases: [*], for an [OPTIONS] request about the server
            itself, and a host and a port, for [CONNECT].

            A client may send a whole URL instead, as it does to a proxy. The
            target is then the URL's path and query, and the URL's host
            replaces the [Host] header (RFC 9112 §3.2.2). *)
    headers : (string * string) list;
        (** The headers, as the client sent them. Over HTTP/2, names are always
            in lowercase. Over HTTP/1.1, they can be in any case: use
            {!Navette_kit.Headers.get} to find a header whatever its case. *)
    body : Body.t;
    protocol : protocol;
    version : int * int;
        (** The version of HTTP in the request, for instance for an access log:
            [(1, 0)] or [(1, 1)] with [`Http1], and [(2, 0)] with [`Http2]. *)
    https : bool;
        (** Whether the client sent the request over TLS: whether the connection
            is, or what the proxy says, if the configuration has a
            {!Httpd.Server.type-tls_proxy}. *)
    peer : Unix.sockaddr option;
        (** The address at the other end of the connection: the client's, or
            that of the proxy in front of the server. [None] if the driver was
            not given it. *)
    client_certificate : X509.Certificate.t option;
        (** The client's TLS certificate. A client only sends one if the TLS
            configuration has an [authenticator], which has accepted this one.
            Always [None] over OpenSSL: the drivers do not provide it yet. *)
    context : Context.t;
        (** What the middleware attached to the request. Add to it rather than
            replace it: the server keeps there what {!push_stream} and the
            timers of {!Io} need. *)
  }

  val request :
    ?headers:(string * string) list ->
    ?body:Body.t ->
    ?protocol:protocol ->
    ?version:int * int ->
    ?https:bool ->
    ?peer:Unix.sockaddr ->
    ?client_certificate:X509.Certificate.t ->
    ?context:Context.t ->
    ?server:t ->
    Navette_kit.Method.t ->
    string ->
    request
  (** [request meth target] is a request that does not come from a client, to
      test a handler without a server:

      {[
        let response = handler (S.request `GET "/users?page=2")
      ]}

      By default, it has no headers, no body, no address and an empty context,
      and comes over HTTP/1.1, without TLS. [version] follows [protocol].

      {!push_stream}, {!Io.sleep} and {!Io.with_timeout} need a server, for
      their tasks and their timers. If the handler uses them, give one as
      [server]; it does not have to serve anything. Prefer this function to a
      record: a later version may add fields. *)

  type response = {
    status : int;
    headers : (string * string) list;
        (** Sent as they are, except [Content-Length] and [Transfer-Encoding],
            which the server sets from the body. *)
    body : body;
    trailers : unit -> (string * string) list io;
        (** Returns the trailers, the headers to send after the body, such as
            gRPC's [grpc-status]. The server calls it once the body has been
            sent. It does not call it for a [HEAD] request, for a status without
            a body, or over HTTP/1.0. *)
    on_sent : (sent -> unit) option;
        (** What to call once it is known what became of this response, as
            [on_response] of [create] for all of them, and just before it: at
            the same time, with the same rules, and once. It is also called if
            the server gives a 500 in place of this response. But the server
            has to get the response: a middleware that replaces it by another
            has to keep this function, as [{ resp with ... }] does. *)
  }

  val response :
    ?headers:(string * string) list ->
    ?trailers:(unit -> (string * string) list io) ->
    ?on_sent:(sent -> unit) ->
    int ->
    body ->
    response
  (** [response status body] is a response, by default without headers or
      trailers. *)

  val stream :
    ?length:int64 ->
    ?release:(unit -> unit) ->
    (unit -> string option io) ->
    body
  (** [stream ?length ?release next] is [Stream { length; next; release }].
      By default, the length is unknown and [release] does nothing. *)

  val push_stream :
    ?length:int64 ->
    ?release:(unit -> unit) ->
    request ->
    ((string -> (unit, error) result io) -> unit io) ->
    body
  (** [push_stream req f] is a stream whose pieces are pushed: the server calls
      [f write] in a task of its own, and the body ends when [f] returns. It
      suits Server-Sent Events, since [f] knows which events were not sent:

      {[
        let events req =
          S.push_stream req
            ~release:(fun () -> Events.unsubscribe queue)
            (fun write ->
              let rec loop () =
                match Events.next queue with
                | None -> ()
                | Some event -> (
                    match write (Navette_kit.Sse.encode event) with
                    | Ok () -> loop ()
                    | Error _ -> Events.put_back queue event)
              in
              loop ())
      ]}

      [write s] sends a piece. It returns [Ok ()] once the piece is written to
      the socket, which does not say that the client has received it, and an
      error if the response ended before that. Several tasks may call [write];
      their pieces are sent one after the other.

      The server calls [release] exactly once, as for {!val-stream}, even if it
      never called [f]. When the client leaves, [f] is not cancelled: [release]
      should make what [f] waits for return, and [f] should return when [write]
      gives an error. If [f] raises an exception, the response is cut short, and
      the exception goes to [on_error].

      With [length], the response has a [Content-Length]. If the pieces are
      longer in total, or shorter once [f] returns, the response is cut short,
      and [on_error] gets the exception. By default, the length is unknown.

      Raises [Invalid_argument] if [req] does not come from a server (see
      {!val-request}). *)

  val upgrade :
    ?headers:(string * string) list ->
    protocol:string ->
    (Upgraded.t -> unit io) ->
    response
  (** [upgrade ~protocol f] is a [101 Switching Protocols] response, which
      switches the connection to [protocol], such as ["websocket"]. The server
      then calls [f] with the connection. The response has the [Connection] and
      [Upgrade] headers that the switch requires, and they replace those in
      [headers].

      The request must use HTTP/1.1, and its body, if any, must have been read
      to its end. Raises [Invalid_argument] if [protocol] is not of the form
      [name] or [name/version]. *)

  val watch_client :
    request -> ([ `Stopped_sending | `Gone of error ] -> unit) -> unit -> unit
  (** [watch_client req f] calls [f] if the client leaves before the response is
      complete. It is for a handler that waits for long before it answers, such
      as long polling, and lets it give up. It returns a function that stops the
      watch.

      - [f (`Gone e)] says that the request has ended, and that its response
        would go nowhere. The connection failed or closed, the client reset the
        request's stream, or the program ended the request. This comes at most
        once, and nothing follows it.
      - [f `Stopped_sending] says that the client has closed its sending side.
        It has most likely left, as a client that closes its connection first
        looks like this. But a few clients do so once they have sent their
        request, and still wait for the response. The handler can answer, and
        chooses whether to give up. This comes at most once, and [`Gone] may
        follow.

      What has already happened is told at once, before [watch_client] returns.
      Several functions can watch the same request.

      [f] must not block. It can fulfil a promise, for instance. If it raises an
      exception, that goes to [on_error].

      If no function watches a request over HTTP/1.1, the server only looks for
      the client's leaving after 0.1 second. And it only sees it if it has nothing
      else to read before: read the request's body to its end first. It does not
      see it either if the client has already sent another request, or after a
      [CONNECT]. Nor does it see those that disappear without
      closing anything (see {!Httpd.Server}).

      If [req] does not come from a client (see {!val-request}), [f] is never
      called. *)

  type handler = request -> response io

  val compress_response :
    ?level:int ->
    ?min_size:int ->
    ?encoders:encoder list ->
    request ->
    response ->
    response
  (** [compress_response req resp] compresses the body of [resp], if the client
      accepts it. It uses the encoding that the request's [Accept-Encoding]
      header prefers. If the header prefers several equally, it uses the first
      of [encoders] among them, then gzip, then deflate. If the header prefers
      [identity], the body is not compressed.

      It sets [Content-Encoding], adds [Accept-Encoding] to the [Vary] header,
      and makes a strong [ETag] weak ([W/...]), since the bytes are no longer
      the same. For the same reason, it removes [Accept-Ranges].

      The response is returned unchanged if:

      - its body is [Empty] or [Upgrade], or is shorter than [min_size] bytes
        (256 by default);
      - its status is [1xx], [204] or [206];
      - it has a [Content-Encoding] or a [Content-Range] header, or
        [Cache-Control: no-transform].

      If the client accepts none of the encodings, only the [Vary] header is
      added. So it is for a [304], which must have the [Vary] of the [200] that it
      stands for: the server cannot know whether it would have compressed it.

      A [Stream] body is compressed piece by piece, and the client gets each
      piece at once. This adds a few bytes to each piece, so use pieces of
      several kilobytes unless the client needs small ones quickly.

      [level] is the level of gzip and deflate, from 1 to 9 (6 by default).
      Raises [Invalid_argument] if [level] is out of this range, or if
      [min_size] is negative.

      {b Security (BREACH).} Over TLS, compressing responses that combine
      secrets (such as CSRF tokens or API keys) with attacker-controlled input
      can allow an attacker to recover those secrets. Set
      [Cache-Control: no-transform] on such responses or avoid compressing them. *)

  val compress :
    ?level:int -> ?min_size:int -> ?encoders:encoder list -> handler -> handler
  (** [compress handler] is [handler], with its responses compressed by
      {!compress_response}. *)

  val default_on_error : request option -> exn -> Printexc.raw_backtrace -> unit
  (** What [create] does with an exception by default: it writes it to the
      standard error, with the request's method and path, and the backtrace if
      there is one. It leaves out the query, which may hold secrets. *)

  val connections : t -> int
  (** The connections being served, or in their TLS handshake. *)

  val config : t -> config
  (** The server's configuration. *)

  val set_config : t -> config -> unit
  (** Changes the configuration of a running server, for instance when the
      program reloads its settings:

      {[
        S.set_config server { (S.config server) with read_timeout = 10. }
      ]}

      With the [current_config] argument of [create], the server does it itself.

      [max_connections] applies at once: if it goes down, the connections in
      excess stay, and no other is accepted until there is room. The rest
      applies to the connections accepted from now on: those that are open keep
      the settings that they started with. With OpenSSL, the context's
      protocols change if those of the configuration do: this concerns all the
      servers that use the context.

      Raises [Invalid_argument] as [create] does. *)

  val drain : ?timeout:float -> t -> unit io
  (** Stops the server, but lets the requests in progress finish. The server
      accepts no more connections, and closes the idle ones at once. The others
      close when their requests are complete, and take no new request:

      - over HTTP/1.1, the responses that have not started yet contain
        [Connection: close];
      - over HTTP/2, the server sends a [GOAWAY] frame without an error, and
        refuses new streams with [REFUSED_STREAM].

      If connections remain after [timeout] seconds, [drain] calls
      {!val-close}. The default is 30. With [infinity], [drain] waits without
      limit, and with [0.], it closes the connections at once. Raises
      [Invalid_argument] if [timeout] is negative or [nan]. *)

  val close : t -> unit
  (** Closes all the connections at once, and any that arrives later. The
      requests in progress end as if their clients had left. *)

  (** The driver's basic concurrency operations. They are for libraries that
      work with any driver, such as [Httpd_router]. *)
  module Io : sig
    val return : 'a -> 'a io
    val bind : 'a io -> ('a -> 'b io) -> 'b io
    val map : ('a -> 'b) -> 'a io -> 'b io
    val fail : exn -> 'a io
    val catch : (unit -> 'a io) -> (exn -> 'a io) -> 'a io
    val protect : (unit -> 'a io) -> finally:(unit -> unit) -> 'a io

    val now : unit -> float
    (** The time in seconds, from a clock that never goes back. It is not the
        date. *)

    val sleep : request -> float -> unit io
    (** [sleep req d] waits [d] seconds, or not at all if [d <= 0.], with the
        timers of the server that [req] comes from. Raises [Invalid_argument] if
        [d] is infinite, [nan], or [1e9] or more, or if [req] does not come from
        a server (see {!val-request}). *)

    val with_timeout :
      request -> float -> (unit -> 'a io) -> [ `Ok of 'a | `Timeout ] io
    (** [with_timeout req d f] runs [f ()] for at most [d] seconds, then cancels
        it and returns [`Timeout]. [infinity] sets no limit, and [0.] returns
        [`Timeout] at once. Async cannot cancel: [f] is only interrupted where
        it waits for this library, and otherwise goes on. Raises
        [Invalid_argument] if [d] is [nan], negative, or finite and [>= 1e9], or
        if [req] does not come from a server. *)
  end
end

(** {1 Writing your own driver} *)

module type RUNNER = Navette_wire.Runner.S
(** What a driver provides to the server: promises, tasks, timers and sockets.
    httpc's drivers provide the same. It is only for writing a driver, and may
    change in any version. *)

(** The server, built from what a driver provides. *)
module Make (R : RUNNER) : sig
  include S with type 'a io = 'a R.io

  val create :
    ?tls:Tls.Config.server ->
    ?config:config ->
    ?pool:Pool.t ->
    ?on_error:(request option -> exn -> Printexc.raw_backtrace -> unit) ->
    ?on_refused:(Unix.sockaddr option -> refusal -> unit) ->
    ?refusal_page:(refused_request -> ((string * string) list * string) R.io) ->
    ?current_config:(unit -> config) ->
    ?on_connection:(Unix.sockaddr option -> admission) ->
    ?on_response:(request -> sent -> unit) ->
    ?connection_scope:R.scope ->
    R.scope ->
    handler ->
    t
  (** A server that calls [handler] for each request, in [scope].

      - With [tls], the connections use TLS. If it has no
        [alpn_protocols], the server offers those of [config.protocols].
        Otherwise it offers the ones in both lists.
      - [on_error] is called when a handler or the stream of a response raises
        an exception, with the request, if the exception concerns one. The
        backtrace may be empty: OCaml records them only if asked, with
        [OCAMLRUNPARAM=b] for instance, and with Lwt and Async, one is known
        only for an exception that the function raises before it first waits. By
        default, {!S.default_on_error}.
      - [on_refused] is called when the server turns away a request or a
        connection itself, with the address at the other end, if it is known. By
        default, it does nothing: on the Internet, scanners cause many of these.
        It must not block. It is not called for a client that leaves, for the
        connections past [max_connections], for those that [on_connection]
        refuses, or for the errors of the HTTP/2 framing.
      - [refusal_page] gives the headers and the body of the response to a
        request that the server refuses, such as a malformed one. The server
        chooses the status, and sets [Content-Length] and [Connection] itself.
        By default, the body is a short text. For instance:

        {[
          ~refusal_page:(fun { status; _ } ->
            return
              ( [ ("Content-Type", "text/html; charset=utf-8") ],
                Printf.sprintf "<h1>Error %d</h1>" status ))
        ]}

        It can wait, to read a file for instance, for [config.header_timeout] at
        most. If it takes longer, raises an exception, or gives a header that is
        not valid, [on_error] gets an exception, and the response is the default
        one. So is it when the client's connection already has more handlers
        and pages in progress than [config.max_concurrent_streams]. Otherwise,
        it is not called when
        the server closes the connection without a response, nor for the 500 of
        a handler that fails: for that one, catch the exceptions in the handler.
        [on_refused] is for the logs, and is called too unless the request had
        already reached the handler.
      - [current_config] is called for each connection, before [on_connection]
        and the TLS handshake.
        If it gives another record than the server's, the server takes it, as
        with {!S.set_config}. So a program that reloads its settings has
        nothing to call: [~current_config:(fun () -> !config)]. Give the same
        record as long as the settings do not change: the server checks a new
        record at each connection, even if its settings are the same.
        [current_config] must not block. If it raises an exception, or if the
        configuration is not valid, [on_error] gets the exception, and the
        server keeps the configuration that it has. Until the first
        connection, that is [config].
      - [pool] is a limit on connections that the server shares with others. By
        default, it has its own, [config.max_connections].
      - [on_connection] is called for each connection, with the address at the
        other end, if it is known, before the connection waits for its place and
        before the TLS handshake. It can refuse the connection, for instance if
        its address has too many, give values to its requests, and learn when it
        closes. It must not block. If it raises an exception, [on_error] gets
        it, and the connection is refused.
      - [on_response] is called once for each request that the handler got, when
        the last byte of the response was given to the system, or once it is
        known that the rest will not go: for an access log, for instance. It is
        also called for the 500 of a handler that fails, for the response to a
        client that has left, and at the end of an upgraded connection, whose
        [bytes] do not count what the program wrote. It must not block. Over
        HTTP/1.1, the end of a response may only be known with that of the next
        one, if the client had already sent the next request.
      - [connection_scope] is for drivers: the scope of the tasks that write to
        the connections. By default, the handlers' scope.

      Raises [Invalid_argument] if:

      - [protocols] is empty;
      - [max_concurrent_streams] is negative or larger than [Int32.max_int];
      - [max_resets] is smaller than 1;
      - [stream_window] or [connection_window] is smaller than 65535 or larger
        than [Int32.max_int];
      - [max_connections] is smaller than 1;
      - a timeout is [nan], zero or negative;
      - [max_target] is smaller than 1, or [max_headers] is not between 1 KiB
        and 1 MiB;
      - [min_data_rate] is negative. *)

  val serve :
    ?next:(unit -> unit) ->
    ?peer:Unix.sockaddr ->
    ?context:Context.t ->
    t ->
    R.socket ->
    unit R.io
  (** Serves a connection that the driver accepted, until it closes, then closes
      the socket. It never fails. [peer] is the address given to the handler.
      [context] has values for the connection's requests, such as its socket. If
      [on_connection] gives a value under the same key, that one is used.

      Without [next], the socket is closed at once if there is no room for it.
      With [next], the connection waits for its place, and [next] is called, once,
      when it has it, or when it was refused: a driver's [listen] accepts the
      next connection only then. *)

  type place
  (** A connection that [on_connection] let in and that has its place in the
      count. *)

  val accept :
    ?next:(unit -> unit) ->
    ?peer:Unix.sockaddr ->
    ?context:Context.t ->
    t ->
    close:(unit -> unit) ->
    (place -> unit R.io) ->
    unit R.io
  (** What {!serve} does before it serves a connection, for a driver with its own
      TLS: [accept t ~close f] calls [on_connection], waits with [next], then
      calls [f], which should do the handshake, call {!serve_tls}, and close the
      connection. If the connection is refused, it calls [close] and not [f]. *)

  val on_make_way : place -> (unit -> unit) -> unit
  (** What to call if the server needs the place for another connection during the
      handshake: it should end the handshake, and close the connection. [close]
      by default. *)

  val serve_tls :
    ?started:float ->
    ?peer:Unix.sockaddr ->
    ?client_certificate:X509.Certificate.t ->
    place:place ->
    t ->
    protocol:protocol ->
    R.socket ->
    unit R.io
  (** Like {!serve}, for a driver with its own TLS, such as OpenSSL. The driver
      has already done the handshake, which chose [protocol]. The socket reads
      and writes decrypted bytes, and {!S.type-request}'s [https] is [true].

      [started] is the time when the handshake started, given by [R.now]. The
      handshake and the headers of the first request then share
      [header_timeout], as they do with ocaml-tls. The driver must also apply
      [header_timeout] to the handshake itself. Without [started], the headers
      have all of [header_timeout].

      Raises [Invalid_argument] if [t] was created with [~tls], or if
      [protocol] is not in [config.protocols]. *)
end
