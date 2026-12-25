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
- **WebSockets** (milestone 5): HTTP/1.1 RFC 6455 WebSocket client and server
  support now lives in the optional `navette-ws` package (`Navette_ws`),
  built on top of `Client.upgrade` / `Server.upgrade` across Eio, Lwt, Async,
  and OpenSSL. The OpenAI SDK's WebSocket transports can move directly onto
  `navette-ws`. Remaining optional future work: `permessage-deflate`
  (RFC 7692) and WebSockets over HTTP/2 (RFC 8441 Extended `CONNECT`, which
  would require `SETTINGS_ENABLE_CONNECT_PROTOCOL` and `:protocol` in `h2`,
  and is worth it only for many sessions to one host).
- **gRPC** (milestone 5): moving gcloud's gRPC client onto httpc. httpc
  gives the response's trailers (`Body.trailers`), and sends
  PINGs while streams are busy (`http2_busy_ping`); the move itself may
  find more that the client needs.
- **A release**, after which openapi-gen's `httpc` branch can be merged.
  httpc carries its copies of httpun and h2 (`vendor/README.md`).
  `navette-eio-ssl` waits for eio-ssl's next release (Eio 1.4 and
  later). At the release: take out "The packages are not on opam yet"
  from README.md and `doc/index.mld`; give `httpd` and the `navette-*`
  packages index pages of their own, since `doc/` belongs to `httpc`
  only; and replace `doc/index.mld`'s relative links to other packages
  (`../navette-eio/...`), which work on the project's site but not on
  ocaml.org, where each package's pages are under its version. Run
  opam-repository's lower-bounds check: only OCaml 4.14 has been tried
  below the newest versions of the dependencies.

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
HTTP/1.1 `101` protocol upgrades, HTTP/1.1 and HTTP/2 response trailers,
optional gzip/deflate response compression (`S.compress` /
`S.compress_response`) and pluggable encoders (such as `navette-zstd` for
`Content-Encoding: zstd`), per-body cumulative byte caps (`Body.set_limit`),
default TLS 1.3 session resumption (`Httpd.Server.ticket_cache` for
ocaml-tls; built-in for OpenSSL), HTTP/2 control/reset rate limiting,
conformance tests, external `curl` / `openssl` / `h2spec` interop checks
(`checks/interop/`), and AFL++ fuzzing.

## High-level API (`navette-kit`, `navette-httpc-session`, `navette-httpd-router`)

Implemented across all three layers:

- **`navette-kit`** (stdlib-only, OCaml 4.14+, JSOO/Wasm-safe): methods,
  headers, URLs & RFC 3986 resolution, percent-encoding, query strings,
  forms, media types, RFC 9110 dates & `Retry-After`, RFC 8288 `Link`,
  Basic/Bearer auth & challenges + `constant_time_equal`,
  `Content-Disposition` (RFC 6266/8187), `multipart/form-data`, RFC 6265
  cookies & lock-free `Jar`, redirect rules, and retry backoff — with
  unit tests and AFL++ target `fuzz_kit`.
- **`navette-httpc-session`** (`Httpc_session.Make`): base URLs, default headers,
  credentials, cookie jar, safe redirects, idempotent retries with
  `Retry-After` and timeout budgets, typed bodies, and last-step
  `~prepare` signing hook (verified with AWS SigV4 test vectors and
  HTTP/1.1 & HTTP/2 wire-guarantee tests).
- **`navette-httpd-router`** (`Httpd_router.Make`): path router (`:param`,
  `*wildcard`, `scope`, automatic `HEAD`/`OPTIONS`/`405 Allow`), `Req` /
  `Resp` helpers, and composable middleware (`cors`, `basic_auth`,
  `bearer_auth`, `require_https`, `recover`, `max_body_size`,
  `default_headers`, `logger`, `conditional` ETag/304, `compress`), with
  `Vrun` and real-socket Eio/Lwt/Async integration tests.
- **Not yet included (add if needed):** static file serving (navette-kit has
  `Conditional.check` and `Range`, for the `304`, `412`, `206` and `416`), and `SameSite` enforcement in
  `Cookie.Jar`.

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
  `Body.Reader.schedule_read_in_place`, `Body.Writer.schedule_trailers`,
  direct `Fixed_body` and split-frame fast paths,
  `Client_connection.request_with_string`, the reusable 80 KiB
  DATA staging buffer + per-stream flush budget cap, FIFO cleanup queue,
  `Int.compare` in the scheduler, and padded HEADERS/EOF fixes. To do: open
  the remaining upstream PRs and drop the corresponding fork patches once
  released.
- **Zero-copy streaming and timer reuse (done, benchmarked).** `httpc` and
  `httpd` now include direct-to-plain socket reads, reusable spare buffers
  for pinned swaps, adaptive handover yielding, lazy per-duration deadline
  timer reuse, zero-copy Lwt/OpenSSL `write_bigstring`, zero-copy Async
  `writev`, hoisted read/write loop handlers, and synchronous zero-copy
  `Body.to_string` / `Body.iter_slices` (reaching ~3.55 GiB/s Async /
  3.18 GiB/s Lwt / 2.74 GiB/s Eio `h2c` and ~1.27 GiB/s `h2/openssl` on
  1 MiB loopback `bench_httpd` runs).
- **OpenSSL serial `n=1` latency.** On single-stream 1 KiB round-trips,
  `eio-ssl` and `lwt_ssl` still spend extra overhead on optimistic
  `SSL_read` → `SSL_ERROR_WANT_READ` → retry exception loops; worth
  revisiting if `eio-ssl` / `lwt_ssl` expose a non-throwing poll path.
