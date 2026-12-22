# Changes

## Unreleased

The first version.

- `navette-kit`, `Navette_kit`: HTTP's vocabulary shared by httpc, httpd,
  sessions, routers and SDK runners. Methods (`Method`), headers
  (`Headers`), URLs (`Url`, including `origin`, `same_origin`, `resolve`,
  and `redact` for logs),
  percent-encoding (`Pct`), query strings (`Query`), media types
  (`Media_type`), HTTP dates and `Retry-After` (`Date`, `retry_after`),
  `Link` headers, Basic/Bearer authentication, challenges &
  `constant_time_equal` (`Auth`), `Content-Disposition` (with `basename`,
  a file name safe to join to a directory), `Form`, `Multipart`,
  RFC 6265 `Cookie` & `Jar` (with RFC 6265bis's rules for Secure cookies
  and the `__Secure-` and `__Host-` prefixes), `Redirect` policy (which
  refuses to carry a body to another origin unless asked), `Retry`
  backoff (including `retry-after-ms`), rate-limit headers (`Rate_limit`:
  GitHub's, and the IETF drafts' in both their forms), a client
  cache's conditional requests (`Conditional`), and incremental
  Server-Sent Events (`Sse`). Depends
  on nothing but the standard library, and works with OCaml 4.14+,
  js_of_ocaml and wasm_of_ocaml.
- `httpc-session`, `Httpc_session`: high-level client sessions over any
  `Httpc.Client.S` driver (`Make`), with base URLs, default headers,
  credentials (Basic, Bearer, and custom auth headers, for the origin of the
  base URL only, and stripped on cross-origin redirects), cookie jar,
  derived sessions (`with_`), safe redirect following, idempotent
  retries with `Retry-After`/`retry-after-ms` and `max_elapsed`,
  `on_response`/`on_retry` hooks, non-scoped streaming `send`,
  JSON/form/multipart bodies, a per-attempt `~prepare` signing hook
  (verified with AWS SigV4 vectors and end-to-end tests), told whether the
  request goes where the session's credentials may (`trusted`), and an
  optional response cache (`Cache`) through which `get_string`
  revalidates the responses it has stored, keyed by the request's cookies
  too so that users of one cache stay apart. URLs in errors are redacted.
- `httpd-router`, `Httpd_router`: high-level server counterpart over any
  `Httpd.Server.S` driver (`Make`), with path routing (`:param`, `*wildcard`,
  `scope`, automatic `HEAD`/`OPTIONS`/`405 Allow`), `Req` and `Resp`
  helpers, and composable `Middleware` (CORS, Basic/Bearer auth, error
  recovery, `max_body_size`, logging, conditional `ETag`/`304`,
  compression).
- `navette-zstd`, `Navette_zstd`: optional streaming Zstandard
  (`Content-Encoding: zstd`, RFC 8878) decoder and encoder backed directly
  by `libzstd` (`conf-zstd`), with multi-frame support and
  `ZSTD_d_windowLogMax` DoS capping (8 MiB by default, as RFC 9659 says;
  libzstd 1.4.0 or later); plugs into `Httpc.Client.config.decoders`
  and `Httpd.Server.S.compress ~encoders` across all drivers.
- `navette-ws`, `Navette_ws`: optional RFC 6455 WebSocket client and server
  (`Client.Make`, `Server.Make`) built on top of `httpc` and `httpd`'s
  HTTP/1.1 `Upgrade` handover across all drivers (Eio, Lwt, Async, OpenSSL):
  opening handshake validation, the page's `Origin` checked (`origins`, its
  own host by default), subprotocol negotiation, incremental frame
  parsing and serialization, client masking, fragmentation reassembly with
  message size caps, UTF-8 validation, automatic ping/pong, an optional
  keep-alive (`ping_interval`), and close handshakes with a time limit
  (`close_timeout`).
- `navette-wire`: httpc's copies of httpun and h2, from forks with fixes
  not released upstream, under other names, the signature of the
  drivers' runners (`Runner.S`), and a reader of the HTTP/2 frames that
  h2 does not report. For httpc, httpd and their drivers only: it may
  change in any version.
- `httpd`, `Httpd.Server`: an HTTP server for HTTP/1.1 and HTTP/2, over
  TLS (ALPN) or in clear (HTTP/2 by prior knowledge), written without
  I/O in a functor over the runner. A handler returns a response for a
  request; both bodies stream with back-pressure, and a streamed
  response is told when it ends (`S.stream ~release`); response and request
  trailers over HTTP/1.1 (chunked) and HTTP/2; `Expect: 100-continue`
  handling; HTTP/1.1 `101 Switching Protocols` upgrades (`upgrade`);
  optional gzip/deflate response compression (`compress` /
  `compress_response`, with `Accept-Encoding` negotiation, `Vary`, and
  ETag weakening); per-body cumulative byte caps (`Body.set_limit`); default
  TLS 1.3 session resumption (`ticket_cache`);
  bounds on what a client can make it hold or run (headers uncompressed,
  handlers, output not read, windows kept shut, the HTTP/2 connection's
  window, `connection_window`), HTTP/2 control/reset rate limiting that a
  client's DATA in flight to a stream the server reset does not trip;
  methods, targets and hosts that the RFCs refuse answered with a 400;
  one time limit for the TLS handshake and the first request's head;
  graceful `drain` and `close`, without losing the last response; a
  handler that fails gets a 500, and a body that fails ends its response.
- `httpc`: the connections, the pool and the client, written once
  without I/O and run by the drivers below.
  - HTTP/1.1 over httpun and HTTP/2 over h2, as ALPN chooses, both
    vendored in `navette-wire`, so that a program can link its own
    httpun and h2. The protocols that a client speaks are a list
    (`config.protocols`): HTTP/1.1, HTTP/2 over TLS, and HTTP/2 in clear,
    so that a gRPC client can require HTTP/2.
  - A pool of connections per scheme, host and port: connections reused,
    a cap per host with a queue, idle ones closed, and over HTTP/2
    requests at once on one connection, up to the server's limit.
  - Timeouts: to connect, to wait for a connection, for the response's
    head, for each read of a body, for idle pauses between reads
    (`Body.set_idle_timeout`), and for the whole request (`?deadline`).
    Requests can be cancelled, with the drivers' own cancellation.
  - Requests with a method from a variant (`` `GET ``, `` `POST ``, ...,
    `` `Other ``), and `with_response`, which gives the response to a
    function and then frees the connection whatever happened: a body
    left unread is aborted, unless it has already come whole.
  - Bodies streamed both ways, gzip decompression when asked (camlzip),
    with a limit on the decompressed size, and HTTP/1.1 and HTTP/2
    trailers.
  - Requests sent as given, so that they can be signed beforehand: the
    path and query unchanged, the headers in their order and case, and
    only `Host`, the body's length and `Accept-Encoding: gzip` added.
  - Errors that say whether the request was sent, and counters of what
    happened (`stats`).
  - TLS through ocaml-tls, or the driver's own, chosen when the client
    is made (`create ~tls`), with a client certificate if any
    (`~certificate`): certificates checked by name or address, RSA keys
    of 2048 bits at least, ECDHE only. The configuration record holds the
    rest, from `{ default_config with ... }`.
  - Over HTTP/2, credentials never indexed by HPACK, so that the size of
    the compressed headers tells nothing about them: `Authorization`,
    cookies, and headers whose name says key, token, secret, password or
    session, auth or signature (`sensitive_headers`).
  - Hostile servers: limits on the response's head, on header blocks
    and on decompressed bodies, and on the PING and SETTINGS frames
    whose acknowledgements a server does not read.
  - http URLs only to this machine and those on its link by default
    (`Cleartext_local`), so that a URL written `http://` by mistake does
    not send credentials across the network in the clear.
  - Proxies, from the environment as libcurl reads it or from the
    configuration: http:// and https:// proxies, with CONNECT tunnels
    for https, and SOCKS5 (`socks5://`, `socks5h://`).
  - Happy eyeballs (RFC 8305): IPv6 and IPv4 resolved apart, attempts a
    short delay apart, the first connection winning.
  - Connections handed over after `101 Switching Protocols`, for a
    WebSocket for instance (`upgrade`), with timers and tasks of the
    driver's (`Upgraded.with_timeout`, `timer`, `spawn`).
- Each driver package below provides both client (`httpc`, implementing
  `Httpc.Client.S`) and server (`httpd`, implementing `Httpd.Server.S`)
  libraries for its concurrency runtime:
- `navette-eio`: `navette-eio.httpc` (`Httpc_eio`) and `navette-eio.httpd`
  (`Httpd_eio`), for Eio with ocaml-tls.
- `navette-lwt`: `navette-lwt.httpc` (`Httpc_lwt`) and `navette-lwt.httpd`
  (`Httpd_lwt`), for Lwt with ocaml-tls.
- `navette-async`: `navette-async.httpc` (`Httpc_async`) and
  `navette-async.httpd` (`Httpd_async`), for Async with ocaml-tls.
- `navette-lwt-ssl`: `navette-lwt-ssl.httpc` (`Httpc_lwt_ssl`) and
  `navette-lwt-ssl.httpd` (`Httpd_lwt_ssl`), for Lwt with OpenSSL through
  ocaml-ssl and lwt_ssl. A client context that the caller makes is used as
  it is, but every connection checks that OpenSSL verified the server's
  certificate and name; `configure` gives such a context httpc's settings.
- `navette-eio-ssl`: `navette-eio-ssl.httpc` (`Httpc_eio_ssl`) and
  `navette-eio-ssl.httpd` (`Httpd_eio_ssl`), for Eio with OpenSSL through
  ocaml-ssl and eio-ssl. Not on opam until eio-ssl is released for
  Eio 1.4.
