# httpc

An HTTP client for OCaml, with HTTP/1.1 and HTTP/2, a pool of
connections, and drivers for Eio, Lwt and Async. It is meant first for
the runners of [openapi-gen](https://github.com/ocaml-sdks/openapi-gen),
which send the requests of the [ocaml-sdks](https://github.com/ocaml-sdks)
SDKs.

This is the start of it. [DESIGN.md](DESIGN.md) says what the runners
need from a client, how httpc is built, and in which order. So far there
is one connection, without I/O: TLS through ocaml-tls, and HTTP/1.1
over httpun. Its tests move the bytes by hand between it and a server
that has no I/O either.

## Building

httpun is built from a checkout at the commit in `vendor/HTTPUN_VERSION`:

```sh
git clone https://github.com/anmonteiro/httpun.git ../httpun
git -C ../httpun checkout $(cat vendor/HTTPUN_VERSION)
ln -s ../../httpun vendor/httpun
opam install --deps-only --with-test .
dune runtest
```

## License

ISC.
