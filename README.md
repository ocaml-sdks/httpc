# navette

HTTP for OCaml: a client, httpc, and a server, httpd. Both support
HTTP/1.1 and HTTP/2, with or without TLS, and run with Eio, Lwt or
Async. The code that handles HTTP does no I/O itself. A small package
for each concurrency library, called a driver, reads and writes the
sockets.

Other packages add client sessions with cookies and retries, a router
for the server, WebSockets, and Zstandard compression. The project is
called navette, French for a shuttle, and the names of all its packages
start with it.

The client was written for the
[ocaml-sdks](https://github.com/ocaml-sdks) SDKs, which
[openapi-gen](https://github.com/ocaml-sdks/openapi-gen) generates, but
nothing in it is specific to them.

The documentation is at <https://ocaml-sdks.github.io/navette/>.

## Getting started

The packages are not on opam yet. To use them, pin the repository, then
install the driver for your concurrency library. With `-n`, `opam pin`
does not install every package:

```sh
opam pin add -n git+https://github.com/ocaml-sdks/navette.git
opam install navette-eio
```

This program fetches a page with Eio and prints it. In its dune file,
list the libraries `navette-eio.httpc` and `eio_main`:

```ocaml
let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let client =
    Httpc_eio.create ~sw ~net:(Eio.Stdenv.net env)
      ~clock:(Eio.Stdenv.clock env) ()
  in
  match Httpc_eio.request client `GET "https://example.com/" with
  | Ok { status = 200; body; _ } -> print_string body
  | Ok { status; _ } -> Printf.eprintf "HTTP status %d\n" status
  | Error e -> prerr_endline (Httpc_eio.error_to_string e)
```

`request` returns the whole response. The result is an error if the
request failed, or if the body did not arrive in full. A `404` is not an
error, but a response with that status. To read a large body piece by
piece, use `with_response`, which gives the response to a function and
frees the connection when the function returns. Its result is the one
that the function returned:

```ocaml
let size client url =
  Httpc_eio.with_response client `GET url (fun response ->
      Httpc_eio.Body.fold response.body ~init:0 (fun n piece ->
          n + String.length piece))
```

This program answers every request on port 8080. It uses the libraries
`navette-eio.httpd` and `eio_main`:

```ocaml
let handler (req : Httpd_eio.request) =
  Httpd_eio.response 200 (String ("hello " ^ req.target))

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let server =
    Httpd_eio.create ~sw ~clock:(Eio.Stdenv.clock env) handler
  in
  let socket =
    Eio.Net.listen ~sw ~backlog:128 ~reuse_addr:true (Eio.Stdenv.net env)
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 8080))
  in
  Httpd_eio.listen server socket
```

The type annotation lets OCaml find the fields of the request, such as
`req.target`.

There is one package for each concurrency library. It contains a client
library and a server library:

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

At the debug level, ocaml-tls can log the decrypted traffic, passwords and
tokens included. httpc and httpd turn these messages off, even if your
program turns on debug logs for every library. The `tls_tracing` setting
lets them through.

## The packages

| Package | Contents |
|---|---|
| `navette-httpc` | The client, httpc, without a driver. |
| `navette-httpd` | The server, httpd, without a driver. |
| `navette-eio`, `navette-lwt`, `navette-async`, `navette-eio-ssl`, `navette-lwt-ssl` | The drivers, listed above. |
| `navette-kit` | Functions for headers, URLs, cookies and other parts of HTTP, which the other packages use. |
| `navette-httpc-session` | Client sessions: a base URL, credentials, cookies, redirects and retries. |
| `navette-httpd-router` | Routes and middleware for the server. |
| `navette-ws` | WebSockets, client and server. |
| `navette-zstd` | Zstandard compression, for the client and the server. |
| `navette-wire` | Copies of httpun and h2, the libraries that read and write HTTP/1.1 and HTTP/2. For httpc and httpd only. |

`navette-kit` has no I/O and depends only on OCaml's standard library.
It also works with js_of_ocaml and wasm_of_ocaml. It provides:

- methods, headers and URLs;
- percent-encoding, query strings, forms and multipart bodies;
- media types, dates, `Retry-After`, `Link` and `Content-Disposition`;
- Basic and Bearer credentials, cookies and a cookie jar;
- the rules for following redirects, the delays between retries, and
  rate-limit headers;
- conditional requests (`If-None-Match`, `If-Modified-Since`);
- a parser for Server-Sent Events;
- a function that hides the secrets of a URL before it is logged.

All the packages represent URLs as plain strings, and send the path and
the query exactly as you wrote them. Rewriting a URL, even into an
equivalent one, would break requests that are signed, such as those to
AWS. If your code uses the `uri` package, convert its URLs with
`Uri.to_string`. httpc refuses a URL that contains a user name or a
password: send them in an `Authorization` header instead.

## The client, httpc

httpc keeps connections open and reuses them. It limits the number of
connections to each host, and further requests wait in a queue. Over
HTTP/2, many requests share one connection. With TLS, the server chooses
between HTTP/1.1 and HTTP/2 when the connection opens. A client can also
be limited to HTTP/2, with or without TLS, as gRPC requires.

Each step of a request has its own timeout: waiting for a connection,
connecting, waiting for the response, and reading the body. The error
says which step ran out of time. A request can also have a limit for all
its steps. Requests can be cancelled. The bodies of requests and responses can
be sent and read piece by piece. httpc can decompress gzip responses, with a
limit on the decompressed size. An error says whether the request may have
reached the server, so that you know whether it is safe to send it again.

httpc does not change the path, the query, or the order and case of the
headers. It adds only `Host`, the body's length, and `Accept-Encoding:
gzip` when asked to decompress. So you can sign a request before you
send it, and its signature stays valid. httpc does not follow redirects.
Your program can do it, or you can use a session (below).

httpc supports http://, https:// and SOCKS5 proxies. By default, it
finds them in the same environment variables as curl. They can also be
set in the configuration.

By default, httpc accepts http URLs only for this machine and for
link-local addresses, which cloud metadata servers use. This way, a URL
written `http://` by mistake does not send credentials unencrypted
across the network. The `cleartext` setting changes this. In the same
way, httpc refuses to send a proxy's password unencrypted across the
network, unless `cleartext_proxy_password` is set.

When a host has both IPv6 and IPv4 addresses, httpc tries them in turn,
a quarter of a second apart, and keeps the first connection that opens.
If the IPv6 address does not answer, the request loses a quarter of a
second instead of a whole timeout. RFC 8305 describes this method, known
as "happy eyeballs".

httpc also supports client certificates, with both TLS libraries. When a
server agrees to switch to another protocol, such as WebSocket, httpc
gives the connection to the program.

`navette-httpc-session` adds features for programs that send many requests to
the same API:

- a base URL and default headers;
- credentials, sent only to that API's origin (its scheme, host and
  port). A function of yours can provide a token that expires;
- cookies;
- redirects. A redirect to another origin does not get the credentials,
  and is refused if it would send the request's body there;
- retries, for requests that never reached the server or are safe to send
  twice. The session waits as long as the server asks in `Retry-After`,
  up to a limit;
- JSON, form and multipart bodies. A multipart body can be sent without
  holding it in memory;
- a function called before each attempt, to sign the request;
- an optional cache. The session asks the server whether a stored
  response is still current, and downloads it again only if it changed.

## The server, httpd

You write a handler, a function that takes a request and returns a
response. Both bodies can be read and sent piece by piece, and the
sender waits when the reader is slow. When a streamed response ends, for
whatever reason, httpd calls a function of yours, which can close a file
for instance.

httpd also supports:

- the client's address, and data that a middleware attaches to a request
  for the handler, such as the user;
- requests made by the program, to test a handler without a server;
- streams that the program pushes, such as Server-Sent Events, where it
  learns which events were not sent;
- the client's TLS certificate, with ocaml-tls;
- timers for handlers and middleware, to limit the time of a request;
- `Expect: 100-continue`;
- switching a connection to another protocol, such as WebSocket;
- trailers, the headers sent after a body, over HTTP/1.1 and HTTP/2;
- gzip and deflate compression of responses;
- TLS 1.3 session resumption, which makes a client's later connections
  faster to open.

httpd protects itself from hostile clients. It limits the number of
connections, the size of the headers, the number of handlers that run at
once for a connection, the memory used by request bodies that no handler
has read yet, and the time that each step may take. It answers malformed
requests with a 400. It disconnects HTTP/2 clients that send too many
control frames or cancel too many requests.

An exception in a handler gives the client a 500, and is written to the
standard error, unless you give an `on_error` function. An `on_refused`
function gets the requests and the connections that the server turns
away itself, and the clients that are too slow, which it does not report
otherwise. A `refusal_page` function replaces the short text of the
server's own 400s with a page of yours. For an access log, an `on_response` function gets the status of
each response, the bytes sent, and whether all of it went. A response can
also have its own such function, `on_sent`.

An `on_connection` function can refuse a connection before its TLS
handshake, to limit those of each address for instance. Several servers,
such as one for each certificate, can share a limit on connections, with
`Httpd.Server.Pool`.

A handler that waits for long, as with long polling, can learn that the
client has left with `watch_client`.

To stop a server, `drain` lets the requests in progress finish, and
`close` stops at once.

`navette-httpd-router` chooses a handler from the method and the path of the
request. A path can contain parameters (`:param`) and end with a
`*wildcard`. Routes can be grouped under a prefix, with middleware
(functions that wrap handlers) for the whole group. The router answers
`HEAD` and `OPTIONS` requests, and sends `405 Method Not Allowed`,
without any code of yours. Its middleware covers CORS, Basic and Bearer
authentication, errors, time and body size limits, logging, `ETag` and
`304 Not Modified`, and compression. It can read uploads piece by piece,
without holding the files in memory. By default, authentication refuses
the requests sent without TLS, and cookies are `Secure` and `HttpOnly`.
If your server is behind a proxy that runs TLS, say so with the server's
`tls_proxy` setting.

## WebSockets and Zstandard

`navette-ws` is a WebSocket client and server, built on httpc and httpd.
It checks the opening handshake, and on the server, which web pages may
connect. It agrees on a subprotocol with the other side, joins the
fragments of a message up to a size limit, answers pings, and closes
within a time limit. It can also send pings, to keep a connection open
and to detect that the other side has gone.

`navette-zstd` adds Zstandard compression (`Content-Encoding: zstd`) to
the client and the server, with the C library libzstd. It limits the
memory used to decompress a body.

Both packages depend on httpc and httpd, so installing either one
installs the client and the server.

## Design and testing

[DESIGN.md](DESIGN.md) explains how the packages are built.

Most tests use neither sockets nor real time. They connect the client
and the server in memory, to each other or to a scripted peer, with a
simulated clock. Other tests run every driver on real sockets. They
check that httpc refuses servers with, for example, an expired
certificate or an old TLS version, with both TLS libraries.

The code is also fuzzed every day. The tests replay the inputs found
this way, which are under `fuzz/`.

Two checks are run by hand. `checks/badssl` tries the servers of
badssl.com, and `checks/interop` runs `curl`, `openssl s_client` and,
when it is installed, `h2spec` against httpd.

Benchmarks are under `bench/`. `bench/bench_httpd.exe` measures the
server's speed and memory allocation with each driver and TLS library.
`bench/run.sh` compares ocaml-tls with OpenSSL against lighttpd, and
`bench/run_h2.sh` compares HTTP/2 transfers with Go's `net/http`.

## Compatibility

Until version 1.0, a minor version (0.2.0) may change the interfaces, and
[CHANGES.md](CHANGES.md) says how. A patch version (0.1.1) does not, but
errors, events, settings and other records can gain cases and fields: end
a `match` on an error with a case for the others, and start a
configuration from the default one, as in `{ default_config with ... }`.
The documentation's front page has the details.

## Building

httpc and httpd use modified copies of httpun and h2, whose changes have
been proposed to the original projects. The copies are in this
repository, in the `navette-wire` package, so there is nothing to
install for them (see `vendor/README.md`). To build and test everything:

```sh
opam pin add -n eio-ssl "git+https://github.com/anmonteiro/eio-ssl.git#$(cat vendor/EIO_SSL_VERSION)"
opam install --deps-only --with-test ./*.opam
dune runtest
```

The first command pins eio-ssl to a development version, because the
released one requires an Eio older than 1.4. Without the pin, omit
`./navette-eio-ssl.opam` from `opam install`, and `./navette-eio.opam`
too on OCaml 4.14, then build the other packages:

```sh
dune build -p navette-kit,navette-wire,navette-httpc,navette-httpd,navette-httpc-session,navette-httpd-router,navette-zstd,navette-ws,navette-eio,navette-lwt,navette-lwt-ssl,navette-async @install @runtest
```

## License

ISC, with BSD-3-Clause in `navette-wire` for the copies of httpun and h2
(see their `LICENSE` files under `vendor/`).
