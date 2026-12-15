# httpc

An HTTP client for OCaml, with HTTP/1.1 and HTTP/2, a pool of
connections, and drivers for Eio, Lwt and Async. It is meant first for
the runners of [openapi-gen](https://github.com/ocaml-sdks/openapi-gen),
which send the requests of the [ocaml-sdks](https://github.com/ocaml-sdks)
SDKs.

This is the start of it. [DESIGN.md](DESIGN.md) says what the runners
need from a client, how httpc is built, and in which order. So far,
there is HTTP/1.1, with:

- connections without I/O: TLS through ocaml-tls, or the runner's own,
  and HTTP/1.1 over httpun;
- a pool: connections reused, a cap per host with a queue, idle
  connections closed;
- a client written once over a runner: timeouts that start once a
  request has a connection, cancellation, streamed bodies both ways,
  errors that say whether a request was sent;
- `httpc-eio`, the runner for Eio.

The tests run the client on a virtual clock, against a server that has
no I/O either, and `httpc-eio` on real sockets.

## Building

httpun is built from a checkout at the commit in `vendor/HTTPUN_VERSION`:

```sh
git clone https://github.com/anmonteiro/httpun.git ../httpun
git -C ../httpun checkout $(cat vendor/HTTPUN_VERSION)
ln -s ../../httpun vendor/httpun
opam install --deps-only --with-test ./httpc.opam ./httpc-eio.opam
dune runtest
```

## License

ISC.
