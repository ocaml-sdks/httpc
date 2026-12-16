# To do

What DESIGN.md plans but httpc does not do yet, and ideas to make it more
robust or faster. Each one is waiting for someone to do it, or to decide it
is not worth it.

## From the design

- **Async** (milestone 3): `httpc-async`'s backend in openapi-gen, and
  its OpenSSL package, `httpc-async-ssl`, which waits for async_ssl to
  build with OpenSSL 4.
- **Proxies** (milestone 4): `HTTPS_PROXY`, `HTTP_PROXY` and `NO_PROXY`,
  as libcurl reads them, with `CONNECT` for https.
- **Client certificates** (milestone 4), with ocaml-tls and with OpenSSL.
- **Decompression** (milestone 4) with `decompress`: gzip, which the
  runners ask for on JSON responses. A limit on the decompressed size goes
  with it (see Robustness).
- **WebSockets** (milestone 5): a connection handed over after
  `101 Switching Protocols`, for the OpenAI SDK's WebSocket transports.
- **gRPC** (milestone 5): what gcloud's gRPC client needs to move onto
  httpc. The response's trailers, which h2 reads but the client does not
  give, and PINGs on a timer while long streams are busy, as gcloud's
  `keepalive.ml` sends; httpc sends them only on idle connections and
  after a timeout.
- **The deviations of the HTTP/1.1 conformance corpus**
  (`test/test_conformance.ml`, the cases marked DEVIATION). The corpus is
  one of the conditions for httpc to become a default, with h2spec,
  fuzzed parsers and long runs next to libcurl, which are done. In
  httpun: an LF in the reason phrase is taken as part of it, so a
  Content-Length on the next line is lost; obs-fold fails the response,
  where a user agent must unfold it; `gzip, chunked` is read until the
  connection closes, not as chunks; the `close` option is matched
  exactly, on the last Connection line only, so `Close` or
  `keep-alive, close` leave the connection open; an HTTP/1.0 response
  with Transfer-Encoding and keep-alive keeps the connection. In httpc: a
  101 that no request asked for leaves a connection that takes the next
  request and never writes it; `HTTP/1.1 1000` is dropped as an interim
  response; requests without a body, GET included, carry
  `Content-Length: 0`; a status line cut short by the server's close is
  reported as `Closed_before_response`; a method in lowercase, such as
  `get`, is taken as idempotent and sent again; CONNECT goes with the
  origin-form `/` as its target.
- **A release**, after which openapi-gen's `httpc` branch can be merged.
  It waits for the h2 and httpun fixes, for now in forks
  (`vendor/OCAML_H2_VERSION`, `vendor/HTTPUN_VERSION`), and for eio-ssl's
  next release.

## Limits the design admits

- **A waiting POST holds back the queue.** The pool serves its waiting
  requests in order, so a request that may not be sent twice, waiting for
  a new connection, holds back the requests behind it, which an idle
  connection could take.
- **A stalled handshake with the runner's TLS.** A connection whose
  OpenSSL handshake stalls past `connect_timeout` fails its requests, but
  its socket stays open until the handshake ends: Eio closes it with the
  client's switch, Lwt only when the server gives up.
- **Both address families resolved at once.** The resolver gives IPv6 and
  IPv4 together, so a slow answer for one delays the other, where RFC 8305
  starts with the first answer.

## Robustness

- **Limits on what the server sends**: response heads are capped (see
  DESIGN.md), but not how much of an error body a runner keeps. This
  matters more once httpc decompresses bodies.

## Performance

- **Session resumption with OpenSSL, upstream.** The drivers resume
  sessions with functions from a branch of ocaml-ssl (see the README),
  proposed upstream as savonet/ocaml-ssl#190.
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
