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
  gives the response's trailers over HTTP/2 (`Body.trailers`), and sends
  PINGs while streams are busy (`http2_busy_ping`); the move itself may
  find more that the client needs.
- **A release**, after which openapi-gen's `httpc` branch can be merged.
  It waits for the h2 and httpun fixes, for now in forks
  (`vendor/OCAML_H2_VERSION`, `vendor/HTTPUN_VERSION`), and for eio-ssl's
  next release.

## Limits the design admits

- **No trailers over HTTP/1.1.** httpun reads the trailer section of a
  chunked body and drops it: `Body.trailers` gives them over HTTP/2
  only. gRPC runs over HTTP/2.
- **Both address families resolved at once.** The resolver gives IPv6 and
  IPv4 together, so a slow answer for one delays the other, where RFC 8305
  starts with the first answer.

## Robustness

- **Limits on what the server sends**: response heads are capped (see
  DESIGN.md), and so are decompressed bodies (`max_decompressed`).
  `Body.to_string ~max` caps any body; openapi-gen's runners cap the
  error bodies they keep at 64 KiB as they read them.
- **Plain http:// by default.** httpc sends requests over cleartext TCP
  to any host, as libcurl does, so a base URL written `http://` by mistake
  sends an API key in the clear, with nothing to show for it. httpc
  follows no redirect, so an https:// request is never downgraded. Mobile
  platforms refuse cleartext unless the application allows it (Android
  since API level 28, iOS's App Transport Security); libraries leave it
  to an option (reqwest's `https_only`). Refusing it everywhere would
  break legitimate uses: gcloud's metadata server
  (`http://metadata.google.internal`, at 169.254.169.254), local servers
  such as `wrangler dev`, test servers, and h2c. A middle way is a
  setting, cleartext allowed always, only to loopback and link-local
  addresses (checked on the resolved address, so that a name cannot get
  around it), or never, with "local only" as the default. The proxy
  itself, reached over http://, would stay allowed. To decide.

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
  makes; the bench does not use it yet, so its gain is not measured.
- **Received HTTP/2 data without a copy.** h2's body reader lets the
  application read when it likes (`schedule_read`), so h2 copies each
  DATA frame's payload out of its read buffer. A reader that hands out a
  view of that buffer, valid only during the callback, as haha does, would
  avoid the copy, but it changes h2's API: a proposal for upstream, after
  the copies that need no API change are gone (upstream #270 removes an
  intermediate one).
- **Decompression with zlib.** `lib/gunzip.ml` reads gzip's framing
  itself and gives the deflate data to `decompress`, in OCaml, whose gzip
  decoder had bugs (fixes prepared for upstream). camlzip or bytesrw's
  `bytesrw.zlib`, both bindings to the C zlib, would be the reference
  implementation, and probably faster, at the cost of a C dependency.
  bytesrw also binds zstd, which some servers send. Measure before
  choosing, and keep `fuzz_gunzip`'s checks for whichever is used.
  If decompress stays: once its `src_rem` is exact at the end of the
  stream (branch `fix-inf-src-rem`, for upstream), `lib/gunzip.ml` no
  longer has to call `De.Inf.decode` until `src_rem` stops changing, nor
  to keep the last bytes of the previous input (`recent`).
