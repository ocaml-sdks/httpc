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

## httpd

- **Graceful shutdown (`drain`).** `Server.close` currently shuts down every
  connection at once. Add a graceful drain mode that stops accepting new
  connections, sends `GOAWAY` (HTTP/2) / `Connection: close` (HTTP/1.1), and
  waits for in-flight requests to finish up to a deadline.
- **HTTP/2 server DoS / control-frame rate limiting.** Bound rapid stream
  resets (`RST_STREAM`, CVE-2023-44487), `PING` floods, `SETTINGS` floods, and
  zero-length `DATA` / `CONTINUATION` floods.
- **HTTP/2 request trailers.** `Body.trailers` currently returns `[]` over
  HTTP/2; expose `ocaml-h2`'s received request trailers through `Body.trailers`
  once delivered cleanly.
- **HTTP/1.1 `Upgrade` / WebSockets.** Support `101 Switching Protocols` on
  `httpd` for server-side WebSockets (mirroring `Httpc.Client.upgrade`).
- **Benchmarks and driver hardening.** Add `httpd` throughput/latency
  benchmarks and real-socket integration tests for `header_timeout`,
  `idle_timeout`, `read_timeout`, `write_timeout`, `max_connections`, and
  `Expect: 100-continue` across all five drivers (including OpenSSL handshake
  timeouts/limits in `navette-eio-ssl` and `navette-lwt-ssl`).
- **CI fuzzing findings (run `50380191977` on `4919163`).** Twelve of 14
  `fuzz_httpd` crashes and 28 of 89 `fuzz_h1_server` crashes are already fixed
  on `main`; remaining items to address:
  - `ocaml-h2`: `Reqd.deliver_trailer_headers` (`vendor/ocaml-h2/lib/reqd.ml:602`)
    hits `assert false` when trailing `HEADERS` arrive before any `DATA` frame
    (stream still in `Open FullHeaders`) or on a closed/errored stream (28
    crashes in `fuzz_h2_server`).
  - `httpd`: `fuzz_httpd` hits `Vrun.run: too much time` (2 crashes, e.g.
    `id:000010`) when a handler stops reading an HTTP/1.1 body early via
    `Body.to_string ~max` and malformed trailing bytes follow before EOF.
  - `fuzz_h1_server`: `on_eof` calls `Reqd.respond_with_string` without
    guarding against `Failure` after `error_handler` closes the request body
    (61 crashes).
  - `fuzz_h2_server`: chunking divergence when multiple malformed frames arrive
    in one read buffer vs one byte at a time (227 crashes; `parse.ml`
    processes subsequent frames in the buffer after a connection error before
    `next_read_operation` is checked).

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

## Performance

- **ocaml-ssl's release.** Session resumption and read-ahead
  (`Ssl.set_read_ahead`; a large HTTP/1.1 download takes about 11% less
  CPU) with OpenSSL need functions merged in ocaml-ssl
  (savonet/ocaml-ssl#190, #199) but not released. The drivers had them,
  with ocaml-ssl pinned: the branch `openssl-unreleased` keeps that code,
  to merge back once ocaml-ssl is released.
- **One copy fewer when reading.** With OpenSSL or plain TCP, the bytes
  a socket gives now go straight to httpun's or h2's buffer, and a
  download allocates 1.3 bytes for each byte of body, down from 2.3
  (`bench/run.sh` prints it). With ocaml-tls it allocates 7.6, mostly
  in ocaml-tls's decryption. `Body.next_slice` gives each chunk as a
  slice of the codec's bigstring, without the string that `Body.next`
  makes. In the bench, which drops the body
  (`BENCH_READ=next_slice bench/run.sh`), a download with OpenSSL then
  allocates 0.3 bytes for each byte, and takes 1.8 user instructions a
  byte instead of 4.3 over HTTP/1.1, 3.8 instead of 8.9 over HTTP/2:
  about half the CPU. With ocaml-tls, it allocates 6.7 bytes a byte, and
  takes 11% fewer instructions. A 1 KiB response allocates 1.1 KB less,
  for the same instructions.
- **Received HTTP/2 data without a copy.** h2 copied each DATA frame's
  payload out of its read buffer, since its body reader lets the
  application read when it likes. The fork's `pr/data-view` adds
  `Body.Reader.schedule_read_in_place`: a frame that comes while a read
  waits is handed over as a slice of the bytes read, and httpc leaves those
  bytes where they are until the caller reads again. For the caller to be
  waiting, the reading task yields (`RUNNER.yield`) after handing a caller
  its response or a chunk. A 64 MiB download from lighttpd over OpenSSL
  and HTTP/2 then takes 2.3 user instructions a byte instead of 4.0, with
  2 major collections instead of 62; with ocaml-tls, 3% fewer. Against
  Go's server (`bench/run_h2.sh`, 1 MiB downloads), user instructions go
  from 27% fewer (100 at once, in clear, Eio) to 8% more (one at a time,
  OpenSSL, Eio), and major collections nearly vanish but with ocaml-tls.
  To do: propose the branch upstream, then pin its release. Where the
  runner's read waits anyway (Eio over io_uring, in clear), the yield is
  not needed and costs 1,000 to 2,000 instructions a chunk; a connection
  could yield only once it has seen a read come before its caller took
  the last chunk. Each read that waits also starts a
  `read_timeout` timer, a fiber with Eio, which a deadline checked by one
  timer per connection would avoid. A caller that holds a chunk while more
  comes makes the connection read into a new buffer: a second buffer,
  reused, would save that allocation.
