# To do

What DESIGN.md plans but httpc does not do yet, and ideas to make it more
robust or faster. Each one is waiting for someone to do it, or to decide it
is not worth it.

## From the design

- **Async** (milestone 3): the OpenSSL package, `httpc-async-ssl`, which
  waits for async_ssl to build with OpenSSL 4.
- **Proxies beyond http://** (milestone 4): https:// proxies, with TLS to
  the proxy and, for https URLs, TLS inside it; SOCKS 4 and 5; and proxy
  authentication other than Basic (Digest, NTLM, Negotiate), which
  libcurl has when asked. httpc fails the requests that would go through
  such a proxy.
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
  httpc carries its copies of httpun and h2 (`vendor/README.md`). The
  OpenSSL drivers wait for ocaml-ssl's next release (session resumption)
  and eio-ssl's (Eio 1.4 and later).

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
- **A monotonic clock.** The drivers' `now` is the system's clock
  (`Unix.gettimeofday`), from which httpc computes its deadlines and a
  connection's idle and busy times: when the clock is set back, timeouts
  come late, and when it is set forward, early. Eio has a monotonic
  clock; Lwt and Async would need `mtime`.

## Performance

- **Session resumption with OpenSSL, upstream.** The drivers resume
  sessions with functions from a branch of ocaml-ssl (see the README).
  They are merged upstream (savonet/ocaml-ssl#190), not released yet;
  the pin can then go.
- **Read-ahead with OpenSSL.** OpenSSL reads each record in two
  system calls, its header then the rest. With `SSL_CTX_set_read_ahead`,
  a small request takes two reads instead of three, and a large HTTP/1.1
  download about 11% less CPU; HTTP/2 does not change. ocaml-ssl has
  `Ssl.set_read_ahead` since savonet/ocaml-ssl#199, not released yet. The
  OpenSSL drivers' default context can then turn it on: both call
  `SSL_read` before they wait for the socket, which read-ahead needs.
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
- **Received HTTP/2 data without a copy.** h2's body reader lets the
  application read when it likes (`schedule_read`), so h2 copies each
  DATA frame's payload out of its read buffer. A reader that hands out a
  view of that buffer, valid only during the callback, as haha does, would
  avoid the copy, but it changes h2's API: a proposal for upstream, after
  the copies that need no API change are gone (upstream #270 removes an
  intermediate one).
