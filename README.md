# httpc

An HTTP client for OCaml, with HTTP/1.1 and HTTP/2, a pool of
connections, and drivers for Eio, Lwt and Async. It is meant first for
the runners of [openapi-gen](https://github.com/ocaml-sdks/openapi-gen),
which send the requests of the [ocaml-sdks](https://github.com/ocaml-sdks)
SDKs.

This is the start of it. [DESIGN.md](DESIGN.md) says what the runners
need from a client, how httpc is built, and in which order. So far,
there is:

- connections without I/O: TLS through ocaml-tls, or the runner's own;
  HTTP/1.1 over httpun, or HTTP/2 over h2, as ALPN chooses;
- a pool: connections reused, a cap per host with a queue, idle
  connections closed; over HTTP/2, requests at once on one connection,
  up to the server's limit, and a new connection after GOAWAY;
- a client written once over a runner: timeouts that start once a
  request has a connection, limits on the wait for one and on reads of
  a body, cancellation, streamed bodies both ways, gzip decompression
  when asked, with a limit on the decompressed size, errors that say
  whether a request was sent, and counters of what happened;
- proxies, from the environment as libcurl reads it, or from the
  configuration: http:// proxies, with CONNECT tunnels for https;
- http URLs only to this machine and those on its link by default
  (loopback and link-local addresses), so that a URL written `http://`
  by mistake does not send credentials across the network in the clear;
- happy eyeballs (RFC 8305): IPv6 and IPv4 resolved apart, and attempts
  a short delay apart, the first connection winning;
- client certificates, with ocaml-tls and with OpenSSL;
- connections handed over after `101 Switching Protocols`, for a
  WebSocket for instance: the bytes both ways, over the connection's
  TLS, whichever it is, and through a proxy's tunnel;
- `httpc-eio`, the runner for Eio, and `httpc-eio-ssl`, which gives it
  OpenSSL as its TLS;
- `httpc-lwt` and `httpc-lwt-ssl`, the same for Lwt;
- `httpc-async`, the runner for Async, with ocaml-tls only: OpenSSL
  waits for async_ssl to build with OpenSSL 4.

The tests run the client on a virtual clock, against servers (httpun's
and h2's) that have no I/O either, and the Eio, Lwt and Async runners on
real sockets. They also replay the inputs found by fuzzing httpun's and
h2's clients, HPACK and the whole client (`fuzz/`), which a daily
workflow keeps fuzzing. Servers that https must refuse, an expired
certificate or an old TLS version for instance, are tried with both TLS
libraries; `checks/badssl`, run by hand, tries those of badssl.com.
`bench/run.sh` compares ocaml-tls with OpenSSL against lighttpd.
`bench/run_h2.sh` sends many small requests at once over one HTTP/2
connection, and downloads, against Go's net/http, with a given checkout
of h2.

## Building

httpun and h2 are built from checkouts of forks, whose changes are
proposed upstream: [httpun's](https://github.com/ocaml-sdks/httpun) at the
commit in `vendor/HTTPUN_VERSION`, and
[h2's](https://github.com/ocaml-sdks/ocaml-h2) at the commit in
`vendor/OCAML_H2_VERSION`:

```sh
git clone https://github.com/ocaml-sdks/httpun.git ../httpun
git -C ../httpun checkout $(cat vendor/HTTPUN_VERSION)
ln -s ../../httpun vendor/httpun
git clone https://github.com/ocaml-sdks/ocaml-h2.git ../ocaml-h2
git -C ../ocaml-h2 checkout $(cat vendor/OCAML_H2_VERSION)
ln -s ../../ocaml-h2 vendor/ocaml-h2
opam pin add -n eio-ssl "git+https://github.com/anmonteiro/eio-ssl.git#$(cat vendor/EIO_SSL_VERSION)"
opam pin add -n ssl "git+https://github.com/vouillon/ocaml-ssl.git#$(cat vendor/OCAML_SSL_VERSION)"
opam install --deps-only --with-test ./*.opam
dune runtest
```

eio-ssl is pinned because its release needs Eio before 1.4; its
development version, at the commit in `vendor/EIO_SSL_VERSION`, works
with later ones. ocaml-ssl is pinned to a branch that adds session
resumption, at the commit in `vendor/OCAML_SSL_VERSION`, which
`httpc-eio-ssl` and `httpc-lwt-ssl` use. Without them, build the other
packages alone:

```sh
dune build -p httpc,httpc-eio,httpc-lwt,httpc-async @install @runtest
```

## License

ISC.
