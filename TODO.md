# To do

What DESIGN.md plans but httpc does not do yet, and ideas to make it more
robust or faster. Each one is waiting for someone to do it, or to decide it
is not worth it.

## From the design

- **Async** (milestone 3): the OpenSSL package, `navette-async-ssl`, which
  waits for async_ssl to build with OpenSSL 4.
- **Proxies** (milestone 4): proxy authentication other than Basic
  (Digest, NTLM, Negotiate), which libcurl has when asked, and SOCKS 4.
  httpc fails the requests that would go through a SOCKS 4 proxy. With
  OpenSSL (`Runner_tls`), https URLs through an https:// proxy fail too:
  ocaml-ssl has no BIO of memory to run TLS inside TLS; a socket pair
  and a task that copies would do it. TLS options of the proxy's own
  (a client certificate, other CAs), as libcurl's `CURLOPT_PROXY_SSL*`,
  and resuming the proxy's TLS sessions.
- **Client certificates beyond the PEM record** (milestone 4): with
  ocaml-tls, encrypted PEM keys, which x509 does not read (PKCS #12 it
  does, with its password); a certificate for each host or each request,
  which the pool would then have to key by. With OpenSSL, a context of
  one's own already takes encrypted keys.
- **WebSockets** (milestone 5): httpc hands a connection over after
  `101 Switching Protocols` (`Client.upgrade`), and leaves the frames to
  the caller. The OpenAI SDK's WebSocket transports, which open their own
  TLS connections, can move onto it, keeping the `websocket` library for
  the frames; they check `Sec-WebSocket-Accept` themselves. Over HTTP/2
  (RFC 8441), sessions would share a connection, but only with servers
  that send `SETTINGS_ENABLE_CONNECT_PROTOCOL`, h2 knows neither that
  setting nor the `:protocol` pseudo-header, and a session would share
  its connection's flow control, GOAWAY and lifetime: worth it only for
  many sessions to one host.
- **gRPC** (milestone 5): moving gcloud's gRPC client onto httpc. httpc
  gives the response's trailers (`Body.trailers`), and sends
  PINGs while streams are busy (`http2_busy_ping`); the move itself may
  find more that the client needs.
- **A release**, after which openapi-gen's `httpc` branch can be merged.
  httpc carries its copies of httpun and h2 (`vendor/README.md`).
  `navette-eio-ssl` waits for eio-ssl's next release (Eio 1.4 and later).

## Robustness

- **Limits on what the server sends**: response heads are capped (see
  DESIGN.md), and so are decompressed bodies (`max_decompressed`).
  `Body.to_string ~max` caps any body; openapi-gen's runners cap the
  error bodies they keep at 64 KiB as they read them.
- **Revocation.** Neither TLS library checks whether a server's
  certificate was revoked (`checks/badssl`: revoked.badssl.com is
  accepted), and neither do most HTTP libraries; browsers rely on lists
  their vendors push. OCSP stapling would check none of the SDKs' API
  servers today: none of them staples, and most certificates no longer
  name an OCSP server (Let's Encrypt dropped OCSP in 2025). CRLs work with
  x509, as `chain_of_trust ~crls`, but a client would have to fetch them
  over http:// after the handshake, cache them, and choose what a failed
  fetch means. Worth doing as an option if someone asks.

## Server (`httpd`)

`httpd` serves HTTP/1.1 and HTTP/2 across Eio, Lwt, Async, and OpenSSL
(`navette-eio-ssl`, `navette-lwt-ssl`), with `Expect: 100-continue`,
HTTP/1.1 `101` protocol upgrades, default TLS 1.3 session resumption
(`Httpd.Server.ticket_cache` for ocaml-tls; built-in for OpenSSL),
HTTP/2 control/reset rate limiting, conformance tests, and AFL++ fuzzing.
Remaining items:

- **HTTP/1.1 response trailers**: currently dropped over HTTP/1.1 (sent over
  HTTP/2); emit a chunked trailer section when a handler supplies trailers.
- **Response compression**: optional gzip/deflate helper for handlers that
  want automatic `Accept-Encoding` negotiation.
- **External interop checks**: run `h2spec` / `curl` / `nghttp` against
  `httpd` in addition to the built-in conformance suite.

## Performance

- **ocaml-ssl's release.** Client session resumption and read-ahead
  (`Ssl.set_read_ahead`; a large HTTP/1.1 download takes about 11% less
  CPU) with OpenSSL need functions merged in ocaml-ssl
  (savonet/ocaml-ssl#190, #199) but not released. The drivers had them,
  with ocaml-ssl pinned: the branch `openssl-unreleased` keeps that code,
  to merge back once ocaml-ssl is released.
- **Upstreaming vendored `httpun` and `ocaml-h2` patches.** The conformance
  and performance branches (`pr/*` on `ocaml-sdks/httpun` and
  `ocaml-sdks/ocaml-h2`, with drafts in `~/tmp/upstreaming/`) cover
  `Body.Reader.schedule_read_in_place`, direct `Fixed_body` and split-frame
  fast paths, `Client_connection.request_with_string`, the reusable 80 KiB
  DATA staging buffer + per-stream flush budget cap, FIFO cleanup queue,
  and `Int.compare` in the scheduler. To do: open the remaining upstream PRs
  and drop the corresponding fork patches once released.
- **Zero-copy streaming and timer reuse (done, benchmarked).** `httpc` and
  `httpd` now include direct-to-plain socket reads, reusable spare buffers
  for pinned swaps, adaptive handover yielding, lazy per-duration deadline
  timer reuse, zero-copy Lwt/OpenSSL `write_bigstring`, and synchronous
  zero-copy `Body.to_string` / `Body.iter_slices` (reaching ~3.1 GiB/s `h2c`
  and ~1.15 GiB/s `h2/openssl` on 1 MiB loopback `bench_httpd` runs).
- **OpenSSL serial `n=1` latency.** On single-stream 1 KiB round-trips,
  `eio-ssl` and `lwt_ssl` still spend extra overhead on optimistic
  `SSL_read` → `SSL_ERROR_WANT_READ` → retry exception loops; worth
  revisiting if `eio-ssl` / `lwt_ssl` expose a non-throwing poll path.
