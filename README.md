# httpc and httpd

HTTP for OCaml: a client, httpc, and a server, httpd. Both speak
HTTP/1.1 and HTTP/2, over TLS or in clear, and run with Eio, Lwt or
Async. Each is written once, without I/O of its own, and a small driver
for each concurrency library does the reading and writing. Around them
are packages for what most programs need next: client sessions with
cookies and retries, a router for the server, WebSockets and Zstandard.
Their names start with `navette`, French for a shuttle.

The client was written to send the requests of the
[ocaml-sdks](https://github.com/ocaml-sdks) SDKs, whose code
[openapi-gen](https://github.com/ocaml-sdks/openapi-gen) generates, but
nothing in it is specific to them.

The documentation is at <https://ocaml-sdks.github.io/httpc/>.

## Getting started

The packages are not on opam yet. To use them, pin the repository
without installing every package, then install the driver for your
concurrency library:

```sh
opam pin add -n git+https://github.com/ocaml-sdks/httpc.git
opam install navette-eio
```

This program fetches a page with Eio and prints it. Its dune file names
the library `navette-eio.httpc`:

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
`with_response` frees the connection when the function returns, whatever
happened to the body.

This one answers every request on port 8080, with the library
`navette-eio.httpd`:

```ocaml
let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let server =
    Httpd_eio.create ~sw ~clock:(Eio.Stdenv.clock env) (fun req ->
        Httpd_eio.response 200 (String ("hello " ^ req.target)))
  in
  let socket =
    Eio.Net.listen ~sw ~backlog:128 ~reuse_addr:true (Eio.Stdenv.net env)
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 8080))
  in
  Httpd_eio.listen server socket
```

Each concurrency library has its package, with a client library and a
server library:

| Library | Package | Client | Server |
|---|---|---|---|
| Eio | `navette-eio` | `navette-eio.httpc` (`Httpc_eio`) | `navette-eio.httpd` (`Httpd_eio`) |
| Lwt | `navette-lwt` | `navette-lwt.httpc` (`Httpc_lwt`) | `navette-lwt.httpd` (`Httpd_lwt`) |
| Async | `navette-async` | `navette-async.httpc` (`Httpc_async`) | `navette-async.httpd` (`Httpd_async`) |

These use ocaml-tls for TLS. `navette-eio-ssl` and `navette-lwt-ssl` use
OpenSSL instead, with the modules `Httpc_eio_ssl`, `Httpd_eio_ssl`,
`Httpc_lwt_ssl` and `Httpd_lwt_ssl`. There is no OpenSSL package for
Async yet, because async_ssl does not build with OpenSSL 4.
`navette-eio-ssl` also needs a development version of eio-ssl: see
[Building](#building). The Eio packages need OCaml 5.1 or later; the
others work from OCaml 4.14.

## The packages

| Package | What it holds |
|---|---|
| `httpc` | The client: connections, the pool, and the requests. |
| `httpd` | The server. |
| `navette-eio`, `navette-lwt`, `navette-async`, `navette-eio-ssl`, `navette-lwt-ssl` | The drivers, above. |
| `navette-kit` | HTTP's vocabulary, shared by all the others. |
| `httpc-session` | Client sessions: base URLs, credentials, cookies, redirects, retries. |
| `httpd-router` | Routes and middleware for the server. |
| `navette-ws` | WebSockets, client and server. |
| `navette-zstd` | Zstandard compression, for both sides. |
| `navette-wire` | httpc's and httpd's copies of httpun and h2. For their use only. |

`navette-kit` depends on nothing but OCaml's standard library, and works
with js_of_ocaml and wasm_of_ocaml. It has methods, headers and URLs;
percent-encoding, query strings, forms and multipart bodies; media types,
dates and `Retry-After`; `Link` headers; Basic and Bearer credentials;
`Content-Disposition`; cookies and a cookie jar; the rules for following
a redirect; retry backoff; rate-limit headers; conditional requests;
redacting URLs for logs; and a Server-Sent Events parser.

URLs are plain strings everywhere. Nothing normalizes or re-encodes them
behind the caller's back, which would break signed requests such as AWS
SigV4. If your code uses the `uri` package, convert with `Uri.to_string`,
without user information in the URL: httpc refuses it, and credentials
go in an `Authorization` header.

## The client, httpc

Connections are pooled per host, with a limit on their number and a
queue for the requests that wait. Over HTTP/2, many requests share one
connection, and the server's protocol is chosen when the connection
opens. A client can also be limited to HTTP/2, over TLS and in clear,
as gRPC requires.

Each step of a request has its own timeout: waiting for a connection,
connecting, waiting for the response, and reading the body. Requests can
be cancelled. Bodies stream both ways, and gzip responses can be
decompressed, with a limit on the decompressed size. An error says
whether the request may have reached the server, so that you know
whether it is safe to send it again.

httpc sends a request as it is given: the path and query unchanged, the
headers in their order and case. It adds only `Host`, the body's length,
and `Accept-Encoding: gzip` when asked to decompress. A request signed
beforehand stays signed. httpc does not follow redirects either: that is
the caller's choice, or a session's.

Proxies come from the environment, as curl reads it, or from the
configuration. httpc supports http://, https:// and SOCKS5 proxies.

By default, http URLs only reach this machine and the machines on its
local link, such as a cloud's metadata server. A URL written `http://`
by mistake then cannot send credentials across the network unencrypted.

When a host has both IPv6 and IPv4 addresses, httpc tries them in turn,
a quarter of a second apart, and keeps the first connection that opens.
This is the "happy eyeballs" algorithm of RFC 8305: a host whose IPv6
address does not answer costs a quarter of a second, not a whole timeout.

httpc also supports client certificates, with both TLS libraries, and
hands over the connection after `101 Switching Protocols`, for
WebSockets.

`httpc-session` adds what a program that talks to one API needs: a base
URL and default headers, credentials sent only to that API's origin,
cookies, redirects followed safely, retries of idempotent requests with
`Retry-After`, JSON, form and multipart bodies, a hook to sign each
attempt, and an optional cache of responses to revalidate. A redirect
to another origin drops the credentials, and is refused if it would
carry the request's body there.

## The server, httpd

A handler takes a request and returns its response. Both bodies stream,
and each waits for its reader. httpd supports `Expect: 100-continue`,
upgrades after `101 Switching Protocols`, trailers over HTTP/1.1 and
HTTP/2, gzip and deflate compression of responses, and TLS 1.3 session
resumption. A streamed response is told when it ends, however it ends,
so that it can free what it holds.

A server faces clients that may be hostile. httpd limits what one can
make it hold or run: the number of connections, the headers, the
handlers running at once, the bytes waiting in its HTTP/2 windows, and
the time each step may take. It answers malformed requests with a 400,
and HTTP/2 clients that flood it with control frames or resets lose
their connection. `drain` lets the requests in progress finish; `close`
stops at once.

`httpd-router` routes requests by method and path, with `:param` and
`*wildcard` segments and groups of routes that share a prefix and their
middleware. It answers `HEAD`, `OPTIONS` and `405 Method Not Allowed`
itself. Its middleware covers CORS, Basic and Bearer authentication,
errors, body size limits, logging, `ETag` and `304 Not Modified`, and
compression.

## WebSockets and Zstandard

`navette-ws` is a WebSocket client and server, on top of the upgrade
that httpc and httpd both provide. It checks the opening handshake and
the page's origin, negotiates a subprotocol, reassembles fragmented
messages up to a size limit, answers pings, and closes within a time
limit. It can also send pings to keep a connection alive.

`navette-zstd` decodes and encodes `Content-Encoding: zstd` with
libzstd, for the client and the server, and limits the memory that a
compressed body can ask the decoder for.

Both depend on httpc and httpd, so a program that is only a client
installs the server too.

## Design and testing

[DESIGN.md](DESIGN.md) explains how the packages are built.

Most tests run the client and the server on a virtual clock, against
each other or against scripted peers, without sockets. Others run every
driver on real sockets. The tests also replay the inputs found by
fuzzing, under `fuzz/`, and a daily workflow keeps fuzzing. Servers that
https must refuse, such as one with an expired certificate or an old TLS
version, are tried with both TLS libraries. `checks/badssl`, run by
hand, tries the servers of badssl.com, and `checks/interop` runs `curl`,
`openssl s_client` and, when it is installed, `h2spec` against httpd.

Benchmarks live under `bench/`. `bench/bench_httpd.exe` measures the
server's throughput, latency and allocation with each driver and TLS
library. `bench/run.sh` compares ocaml-tls with OpenSSL against
lighttpd, and `bench/run_h2.sh` compares HTTP/2 transfers with Go's
`net/http`.

## Building

httpc and httpd use their own copies of httpun and h2, taken from forks
whose fixes are proposed upstream. They are in the `navette-wire`
package of this repository (see `vendor/README.md`) and need no setup:

```sh
opam pin add -n eio-ssl "git+https://github.com/anmonteiro/eio-ssl.git#$(cat vendor/EIO_SSL_VERSION)"
opam install --deps-only --with-test ./*.opam
dune runtest
```

The eio-ssl pin is there because the released eio-ssl requires an Eio
older than 1.4. Its development version, at the commit recorded in
`vendor/EIO_SSL_VERSION`, works with later versions. Without the pin,
omit `./navette-eio-ssl.opam` from `opam install`, and
`./navette-eio.opam` too on OCaml 4.14, then build the other packages:

```sh
dune build -p navette-kit,navette-wire,httpc,httpd,httpc-session,httpd-router,navette-zstd,navette-ws,navette-eio,navette-lwt,navette-lwt-ssl,navette-async @install @runtest
```

## License

ISC, with BSD-3-Clause in `navette-wire` for the copies of httpun and h2
(see their `LICENSE` files under `vendor/`).
