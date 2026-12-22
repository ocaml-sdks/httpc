# httpc

An HTTP client for OCaml. It speaks HTTP/1.1 and HTTP/2, keeps a pool of
connections, and runs with Eio, Lwt or Async. It was written to send the
requests of the [ocaml-sdks](https://github.com/ocaml-sdks) SDKs, whose
code [openapi-gen](https://github.com/ocaml-sdks/openapi-gen) generates,
but nothing in it is specific to them.

The documentation is at <https://ocaml-sdks.github.io/httpc/>.

## Getting started

httpc is not on opam yet. To use it, pin the repository without installing
all packages at once, then install the driver for your runtime (e.g.
`navette-eio`, `navette-lwt`, or `navette-async`):

```sh
opam pin add -n git+https://github.com/ocaml-sdks/httpc.git
opam install navette-eio
```

Then pick the package for your concurrency library, and its library
`httpc` or `httpd` in your dune file:

| Library | Package | Client library / module | Server library / module |
|---|---|---|---|
| Eio | `navette-eio` | `navette-eio.httpc` (`Httpc_eio`) | `navette-eio.httpd` (`Httpd_eio`) |
| Lwt | `navette-lwt` | `navette-lwt.httpc` (`Httpc_lwt`) | `navette-lwt.httpd` (`Httpd_lwt`) |
| Async | `navette-async` | `navette-async.httpc` (`Httpc_async`) | `navette-async.httpd` (`Httpd_async`) |

These use ocaml-tls for https. `navette-eio-ssl` and `navette-lwt-ssl`
use OpenSSL instead, with the libraries `navette-eio-ssl.httpc` /
`navette-eio-ssl.httpd` (`Httpc_eio_ssl` / `Httpd_eio_ssl`) and
`navette-lwt-ssl.httpc` / `navette-lwt-ssl.httpd` (`Httpc_lwt_ssl` /
`Httpd_lwt_ssl`). There is no OpenSSL package for Async yet, because
async_ssl does not build with OpenSSL 4. `navette-eio-ssl` also needs a
development version of eio-ssl: see [Building](#building).

Each of these pulls in `httpc`, `navette-kit` and `navette-wire`, which
httpc shares with the server, httpd. `navette-kit` holds HTTP's vocabulary
with zero external dependencies (OCaml 4.14+, js_of_ocaml and
wasm_of_ocaml): methods, headers, URLs (`resolve`, `same_origin`),
percent-encoding, query strings, media types, HTTP dates & `Retry-After`,
`Link`, Basic/Bearer auth & challenges, `Content-Disposition`, forms,
multipart bodies, RFC 6265 cookies, redirect rules, retry backoff,
rate-limit headers, conditional requests, URL redaction for logs, and
Server-Sent Events.
`navette-wire` holds httpc's copies of httpun and h2, and the signature of
the drivers' runners.

For higher-level APIs over any driver (`Httpc_*` / `Httpd_*`):
- `httpc-session` (`Httpc_session.Make`): client sessions with base URLs,
  default headers, Basic/Bearer credentials, RFC 6265 cookie jar, safe
  redirects, idempotent retries with `Retry-After`, JSON/form/multipart
  bodies, and a per-attempt `~prepare` hook for request signers (such as
  AWS SigV4).
- `httpd-router` (`Httpd_router.Make`): path routing with `:param` and
  `*wildcard` segments, route groups (`scope`), automatic `HEAD` fallback,
  `OPTIONS` and `405 Allow`, request/response helpers (`Req`, `Resp`), and
  composable middleware (`CORS`, Basic/Bearer auth, error recovery, body
  limits, logging, conditional `ETag`/`304`, compression).
- `navette-zstd` (`Navette_zstd`): optional Zstandard (`Content-Encoding: zstd`,
  RFC 8878) streaming decoder and encoder backed directly by `libzstd`
  (`conf-zstd`), plugging into `Httpc.Client.config.decoders` and
  `Httpd.Server.S.compress ~encoders` across all drivers.
- `navette-ws` (`Navette_ws`): optional RFC 6455 WebSocket client and server
  (`Client.Make`, `Server.Make`) built on top of `httpc`'s and `httpd`'s
  `101 Switching Protocols` handover across all drivers, with handshake
  validation, subprotocol negotiation, incremental frame parsing, client
  masking, fragmentation reassembly with message size caps, UTF-8 validation,
  automatic ping/pong, and graceful close handshakes.

URLs are plain strings across all packages so nothing is normalized or
re-encoded behind the caller's back (which would break signed requests such
as AWS SigV4) and so `navette-kit` stays free of external dependencies. If
your code uses the `uri` opam package, convert at the boundary with
`Uri.to_string` (stripping any `userinfo` credentials, which httpc refuses
in favour of `Authorization` headers) and `Uri.of_string` (note that raw
server targets starting with `//` are parsed as scheme-relative hosts by
`Uri.of_string`; prefer `Req.path` / `Req.query_params` or
`Navette_kit.Query` for server targets).

This program fetches a page with Eio and prints it:

```ocaml
let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let client =
    Httpc_eio.create ~sw ~net:(Eio.Stdenv.net env)
      ~clock:(Eio.Stdenv.clock env) ()
  in
  match
    Httpc_eio.with_response client
      { meth = `GET; url = "https://example.com/"; headers = [];
        body = Empty }
      (fun resp -> Httpc_eio.Body.to_string resp.body)
  with
  | Ok (Ok body) -> print_string body
  | Ok (Error e) | Error e -> prerr_endline (Httpc.Client.error_to_string e)
```

The outer result is the request's; the inner one is the body's.

## What it does

Connections are pooled per host, with a limit on their number and a
queue for the requests that wait. Over HTTP/2, many requests share one
connection, and the server's protocol is chosen when the connection
opens. A client can also be limited to HTTP/2, over TLS and in clear,
as gRPC requires.

Each step of a request has its own timeout: waiting for a connection,
connecting, waiting for the response, and reading the body. Requests can
be cancelled. Bodies can be streamed both ways, and gzip responses can be
decompressed, with a limit on the decompressed size. An error says
whether the request may have reached the server, so that you know
whether it is safe to send it again.

Proxies come from the environment, as curl reads it, or from the
configuration. httpc supports http://, https:// and SOCKS5 proxies.

By default, http URLs only reach this machine and the machines on its
local link, such as a cloud's metadata server. A URL written `http://`
by mistake then cannot send credentials across the network unencrypted.

When a host has both IPv6 and IPv4 addresses, httpc tries them in turn,
a quarter of a second apart, and keeps the first connection that opens
(the "happy eyeballs" algorithm, RFC 8305). A host whose IPv6 address
does not answer costs a quarter of a second, not a whole timeout.

httpc also supports client certificates, with both TLS libraries, and
hands over the connection after `101 Switching Protocols`, for
WebSockets.

[DESIGN.md](DESIGN.md) explains how httpc is built.

## The server, httpd

`httpd`, in this repository too, is an HTTP server for HTTP/1.1 and
HTTP/2, over TLS or in clear, written as httpc is: once, without I/O, in
a functor over the driver's runner. A handler takes a request and
returns its response; both bodies stream, and wait for their reader.
It supports `Expect: 100-continue`, HTTP/1.1 `101` protocol upgrades,
HTTP/1.1 and HTTP/2 trailers, optional gzip/deflate response compression
(`compress`), default TLS 1.3 session resumption, HTTP/2 control/reset
rate limiting, and graceful draining. Each runtime package above provides
its driver (`Httpd_eio`, `Httpd_lwt`, `Httpd_async`, `Httpd_eio_ssl`,
`Httpd_lwt_ssl`) with `create`, `serve`, and `listen` on a listening
socket.

## Testing

Most tests run the client on a virtual clock, against HTTP/1.1 and
HTTP/2 servers that, like the client's connections, do no I/O. Others
run the Eio, Lwt and Async drivers on real sockets.

The tests also replay the inputs found by fuzzing, under `fuzz/`, and a
daily workflow keeps fuzzing. Servers that https must refuse, such as
one with an expired certificate or an old TLS version, are tried with
both TLS libraries. `checks/badssl`, run by hand, tries the servers of
badssl.com, and `checks/interop` runs external `curl`, `openssl s_client`,
and (when installed) `h2spec` interop checks against `httpd`.

Benchmarks live under `bench/`: `bench/bench_httpd.exe` measures
throughput, latency, and allocation across Eio, Lwt, Async, ocaml-tls,
and OpenSSL; `bench/run.sh` compares ocaml-tls with OpenSSL against
lighttpd; and `bench/run_h2.sh` compares HTTP/2 transfers with Go's
`net/http`.

## Building

httpc uses its own copies of httpun and h2, taken from forks whose
fixes are proposed upstream, in the `navette-wire` package of this
repository (see `vendor/README.md`). They need no setup:

```sh
opam pin add -n eio-ssl "git+https://github.com/anmonteiro/eio-ssl.git#$(cat vendor/EIO_SSL_VERSION)"
opam install --deps-only --with-test ./*.opam
dune runtest
```

The eio-ssl pin is there because the released eio-ssl requires an Eio
older than 1.4. Its development version, at the commit recorded in
`vendor/EIO_SSL_VERSION`, works with later versions. `navette-eio` and
`navette-eio-ssl` also require OCaml 5.1 or later. Without the pin, omit
`./navette-eio-ssl.opam` from `opam install` (and `./navette-eio.opam` on
OCaml 4.14) and build the remaining packages:

```sh
dune build -p navette-kit,navette-wire,httpc,httpd,httpc-session,httpd-router,navette-zstd,navette-ws,navette-eio,navette-lwt,navette-lwt-ssl,navette-async @install @runtest
```

## License

ISC, with BSD-3-Clause in `navette-wire` for the vendored copies of httpun
and h2 (see their `LICENSE` files under `vendor/`).
