# To do

What DESIGN.md plans but httpc does not do yet, and ideas to make it more
robust or faster. Each one is waiting for someone to do it, or to decide it
is not worth it.

## From the design

- **Async** (milestone 3): the OpenSSL package, `httpc-async-ssl`, which
  waits for async_ssl to build with OpenSSL 4.
- **Proxies** (milestone 4): `HTTPS_PROXY`, `HTTP_PROXY` and `NO_PROXY`,
  as libcurl reads them, with `CONNECT` for https.
- **Client certificates** (milestone 4), with ocaml-tls and with OpenSSL.
- **WebSockets** (milestone 5): a connection handed over after
  `101 Switching Protocols`, for the OpenAI SDK's WebSocket transports.
- **gRPC** (milestone 5): what gcloud's gRPC client needs to move onto
  httpc. httpc gives the response's trailers over HTTP/2
  (`Body.trailers`); PINGs on a timer while long streams are busy, as
  gcloud's `keepalive.ml` sends, are left: httpc sends them only on idle
  connections and after a timeout.
- **A release**, after which openapi-gen's `httpc` branch can be merged.
  It waits for the h2 and httpun fixes, for now in forks
  (`vendor/OCAML_H2_VERSION`, `vendor/HTTPUN_VERSION`), and for eio-ssl's
  next release.

## Limits the design admits

- **A stalled handshake with the runner's TLS.** A connection whose
  OpenSSL handshake stalls past `connect_timeout` fails its requests, but
  its socket stays open until the handshake ends: Eio closes it with the
  client's switch, Lwt only when the server gives up.
- **No trailers over HTTP/1.1.** httpun reads the trailer section of a
  chunked body and drops it: `Body.trailers` gives them over HTTP/2
  only. gRPC runs over HTTP/2.
- **Both address families resolved at once.** The resolver gives IPv6 and
  IPv4 together, so a slow answer for one delays the other, where RFC 8305
  starts with the first answer.

## Robustness

- **Limits on what the server sends**: response heads are capped (see
  DESIGN.md), and so are decompressed bodies (`max_decompressed`).
  `Body.to_string ~max` caps any body, but openapi-gen's runners do not
  pass it yet, for the error bodies they keep.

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
- **Decompression with zlib.** `lib/gunzip.ml` reads gzip's framing
  itself and gives the deflate data to `decompress`, in OCaml, whose gzip
  decoder had bugs (fixes prepared for upstream). camlzip or bytesrw's
  `bytesrw.zlib`, both bindings to the C zlib, would be the reference
  implementation, and probably faster, at the cost of a C dependency.
  bytesrw also binds zstd, which some servers send. Measure before
  choosing, and keep `fuzz_gunzip`'s checks for whichever is used.
