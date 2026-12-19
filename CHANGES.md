# Changes

## Unreleased

The first version.

- `navette-kit`, `Navette_kit`: what httpc and httpd share. Methods
  (`Method`, whose type is httpc's `meth`), headers as a list of pairs
  (`Headers`), and the parser of absolute http and https URLs (`Url`),
  which keeps the target as written. It depends on nothing but the
  standard library, and works with js_of_ocaml and wasm_of_ocaml.
- `navette-wire`: httpc's copies of httpun and h2, from forks with fixes
  not released upstream, under other names, the signature of the
  drivers' runners (`Runner.S`), and a reader of the HTTP/2 frames that
  h2 does not report. For httpc, httpd and their drivers only: it may
  change in any version.
- `httpd`, `Httpd.Server`: an HTTP server for HTTP/1.1 and HTTP/2, over
  TLS (ALPN) or in clear (HTTP/2 by prior knowledge), written without
  I/O in a functor over the runner. A handler returns a response for a
  request; both bodies stream with back-pressure; response and request
  trailers over HTTP/1.1 (chunked) and HTTP/2; `Expect: 100-continue`
  handling; HTTP/1.1 `101 Switching Protocols` upgrades (`upgrade`);
  optional gzip/deflate response compression (`compress` /
  `compress_response`, with `Accept-Encoding` negotiation, `Vary`, and
  ETag weakening); default TLS 1.3 session resumption (`ticket_cache`);
  HTTP/2 control/reset rate limiting; graceful `drain` and `close`; a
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
    head, for each read of a body, and for the whole request. Requests
    can be cancelled, with the drivers' own cancellation.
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
    session (`sensitive_headers`).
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
    WebSocket for instance (`upgrade`).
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
