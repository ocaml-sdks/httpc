# Changes

## Unreleased

The first version. It contains a client, a server, and packages that
extend them.

### The client: `navette-httpc`

- HTTP/1.1 and HTTP/2. With TLS, the server chooses between the two. The
  configuration can limit the client to some protocols
  (`config.protocols`), so that a gRPC client can require HTTP/2, with
  or without TLS.
- Connections are kept open and reused. Their number is limited for each
  host, and further requests wait in a queue. Idle connections are
  closed.
- Time limits for each step: waiting for a connection, connecting,
  waiting for the response, and reading the body. There are also limits
  for a body that is not read (`Body.set_idle_timeout`), for the time
  until the response's headers (`?headers_timeout`) and for a whole
  request (`?total_timeout`). The error says what the request was doing when
  its time ran out, and the `` `Connect_timeout `` event what a
  connection was doing. Requests can be cancelled.
- `request` returns the whole response. `with_response` gives the
  response to a function, and frees the connection when the function
  returns, even if the body was not read. Its result is the function's.
  `send` returns the response
  before its body is read. A body read once it was given up fails with
  `` `Aborted ``.
- The bodies of requests and responses can be sent and read piece by
  piece. When the client no longer needs a streamed request body, it
  calls its `release` function, whatever the reason. `Body.iter` and
  `Body.fold` read a body piece by piece. Trailers are supported with
  HTTP/1.1 and HTTP/2.
- Decompression of gzip responses, on request, with a limit on the
  decompressed size.
- Requests are sent as given, so that they can be signed. httpc only
  adds `Host`, the length of the body, and `Accept-Encoding: gzip`.
- Errors say whether the request may have reached the server, and give the
  code of an HTTP/2 stream's reset. `stats` counts what happened,
  `on_event` tells what happens to each connection, and `connection_list`
  lists them.
- Over HTTP/2, `config.http2_stream_window` sets how much of a response a
  server may send before it is read.
- After `close`, new requests fail, and those in progress finish.
- TLS with ocaml-tls or OpenSSL, and client certificates. RSA keys must
  have at least 2048 bits.
- By default, the system's CA certificates are read at the first https
  connection (`Ocaml_tls_deferred`), so that a program that only uses
  http, such as one that talks to a local emulator, needs none. Besides
  the system's store, or the file in `SSL_CERT_FILE`, the certificates of
  the directories in `SSL_CERT_DIR` are trusted, as OpenSSL does.
- http URLs only work for this machine and for link-local addresses by
  default (`Cleartext_local`), so that a URL written `http://` by
  mistake does not send credentials unencrypted across the network.
- The password of an http:// or SOCKS5 proxy is only sent to a proxy on
  this machine or its local link, unless `cleartext_proxy_password` is
  set.
- http://, https:// and SOCKS5 proxies, from the environment, as with
  curl, or from the configuration.
- For a host with IPv6 and IPv4 addresses, httpc tries both, a short
  delay apart, and keeps the first connection that opens (RFC 8305).
- `upgrade` switches a connection to another protocol, such as
  WebSocket.
- Protection against hostile servers: limits on the size of the headers
  and of decompressed bodies, and on the HTTP/2 control frames that wait
  for an answer.
- Over HTTP/2, headers that contain credentials are not remembered by
  header compression, because their size could help an attacker guess
  them (`sensitive_headers`).

### The server: `navette-httpd`

- HTTP/1.1 and HTTP/2, with or without TLS.
- A handler takes a request and returns a response. Both bodies can be
  read and sent piece by piece, and the sender waits when the reader is
  slow. When a streamed response ends, the server calls its `release`
  function, whatever the reason.
- HTTP/1.0 clients, including those that ask for `keep-alive`.
- `Expect: 100-continue`, trailers, and switching to another protocol
  (`upgrade`).
- gzip and deflate compression of responses (`compress` and
  `compress_response`).
- TLS 1.3 session resumption by default (`ticket_cache`).
- A setting for servers behind a proxy that runs TLS with the clients
  (`config.tls_proxy`), so that requests say whether the client used
  https.
- Protection against hostile clients: limits on the connections, the
  headers, the handlers that run at once, the unread bodies kept in
  memory, the output that waits, and the rate of HTTP/2 resets and
  control frames. `Body.set_limit` limits the size of a body.
  `min_data_rate` sets a least speed for clients.
- Past `max_connections`, `listen` lets new connections wait, and the
  server closes the unused one that is the oldest to make room. Servers
  can share a limit (`Pool`).
- `on_connection` can refuse a connection before its TLS handshake, give
  values to its requests, and learn when it closes: for a limit for each
  address, for instance.
- `max_target` and `max_headers` limit the head of a request. Past them,
  the server answers 414 or 431.
- `set_config` changes the configuration of a running server. With
  `current_config`, the server asks for it at each connection.
- One time limit for the TLS handshake and the headers of the first
  request together, and others for the next steps.
- Requests whose method, target or host is not valid get a 400.
- A handler that raises an exception gives a 500. If the stream of a
  response fails, the response is cut short. `on_error` gets the
  exception, the request and the backtrace, and writes them to the
  standard error by default.
- `on_refused` gets the requests and the connections that the server
  turns away itself, such as malformed requests and failed TLS
  handshakes, and the clients that it gives up on because they are too
  slow.
- `refusal_page` makes the response to the requests that the server
  refuses itself.
- `on_response` says what became of each response: its status, the bytes
  sent, and whether all of it went. It is for access logs. A response can
  have a function of its own, `on_sent`.
- A request has the client's address (`peer`), the version of HTTP
  (`version`), and a `Context` where a
  middleware leaves data for the handler.
- Each driver's `socket` gives the socket that a request came through.
- `request` and `Body.of_stream` make requests and bodies, to test a
  handler without a server, or to replace a request's body.
- `Body.is_empty` says that a request came without a body.
- `push_stream` is a body whose pieces the program pushes, for
  Server-Sent Events: each write says whether the piece was sent.
- `watch_client` tells a handler that the client has left while it waits,
  for long polling.
- `Io.sleep` and `Io.with_timeout`, with the timers of the request's
  server.
- With ocaml-tls, a request has the client's certificate
  (`client_certificate`).
- `drain` lets the requests in progress finish, and `close` stops at
  once.

### The drivers

Each package contains a client library and a server library:

- `navette-eio`: `Httpc_eio` and `Httpd_eio`, for Eio with ocaml-tls.
- `navette-lwt`: `Httpc_lwt` and `Httpd_lwt`, for Lwt with ocaml-tls.
- `navette-async`: `Httpc_async` and `Httpd_async`, for Async with
  ocaml-tls.
- `navette-lwt-ssl`: `Httpc_lwt_ssl` and `Httpd_lwt_ssl`, for Lwt with
  OpenSSL. You can give the client an OpenSSL context of your own
  (`configure` gives it httpc's settings). Whatever its settings, httpc
  checks the server's certificate and name on every connection.
- `navette-eio-ssl`: `Httpc_eio_ssl` and `Httpd_eio_ssl`, for Eio with
  OpenSSL. This package will not be on opam until eio-ssl has a release
  that works with Eio 1.4.

### Client sessions: `navette-httpc-session`

- A base URL, default headers, and credentials (Basic, Bearer or other
  headers). A function can provide a token that expires. Credentials are only
  sent to the origin of the base URL.
- Cookies.
- Redirects. A redirect to another origin does not get the credentials,
  and is refused if it would send the request's body there, unless the
  policy allows it.
- Retries of requests that were not sent, and after a 429 or a 503 for
  idempotent requests. They respect `Retry-After` and `retry-after-ms`,
  and `headers_timeout` limits their total time. The `retry` record
  sets their number and their delays.
- JSON, form and multipart bodies. A multipart body can also be sent
  piece by piece, for large files (`Multipart_stream`).
- `prepare`, a function called before each attempt, for instance to sign
  the request. Its argument says whether the request may carry the
  session's credentials (`trusted`). The tests use it to sign requests
  as AWS requires (SigV4).
- `on_response` and `on_retry`, two functions that let the program
  follow what happens.
- `with_`, which makes a session from another one, with other settings.
- An optional cache (`Cache`) for `request`. The session asks the
  server whether a stored response is still current. Requests with
  different credentials or cookies do not share their responses.
- Secrets in URLs are hidden in error messages.
- `upgrade` switches a connection to another protocol, such as
  WebSocket, with the session's credentials and cookies.

### Routes for the server: `navette-httpd-router`

- Routes with parameters (`:param`), wildcards (`*wildcard`) and groups
  (`scope`). The router answers `HEAD` and `OPTIONS` requests, and sends
  `405 Method Not Allowed`.
- `basic_auth_as` and `bearer_auth_as` tell the handler who the user is.
- Functions that read requests (`Req`) and build responses (`Resp`).
- Middleware for CORS, Basic and Bearer authentication, exceptions, body
  size limits, logging, `ETag` and `304 Not Modified`, and compression.
- The Basic and Bearer middleware refuses the requests sent without TLS,
  as RFC 10095 recommends. `require_https` does the same for other credentials.
- Cookies are `Secure` and `HttpOnly` by default.
- `Req.fold_multipart` reads an upload piece by piece, without holding
  it in memory.
- `Middleware.timeout` limits the time of a handler.

### WebSockets: `navette-ws`

- A client and a server (RFC 6455) that work with every driver.
- The server checks which web pages may connect (`origins`). By default,
  only its own.
- Choice of a subprotocol, limits on the size of messages, automatic
  answers to pings, a time limit for closing (`config.close_timeout`), and
  optional pings that detect a peer that has gone (`config.ping_interval`).
- `Client.connect_with` opens a WebSocket through a session.

### Zstandard: `navette-zstd`

- Zstandard compression for the client and the server, with libzstd
  1.4.0 or later.
- A limit on the memory that a compressed body can make the decoder use,
  8 MiB by default, the limit of RFC 9659.

### Shared functions: `navette-kit`

- Methods, headers, URLs, percent-encoding, query strings, media types,
  dates, `Retry-After`, `Link`, `Content-Disposition`, forms and
  multipart bodies.
- Basic and Bearer credentials, cookies and a cookie jar, the rules for
  redirects, the delays between retries, rate-limit headers, conditional
  requests, and Server-Sent Events.
- `Url.redact` hides the secrets of a URL before it is logged, and
  `Content_disposition.basename` makes a file name that the other side
  sent safe to use in a directory.
- It depends only on the standard library, and works with OCaml 4.14 and
  later, js_of_ocaml and wasm_of_ocaml.
- `Multipart.Parser` parses a multipart body piece by piece.
- `Conditional.check` and `Range` say what a server has to answer to a
  request with conditions, or for a part of a file.
- `Headers.without_hop_by_hop` gives the headers that a proxy passes on.

### Internal: `navette-wire`

- Copies of httpun and h2 with changes that are not released yet, under
  other names, so that a program can also use the released ones. This
  package is only for httpc, httpd and their drivers, and may change in
  any version.
