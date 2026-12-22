# Fuzzing

Harnesses for the codecs under httpc, for its gzip decoder and its proxy
code, for ocaml-tls and x509, and for the client as a whole:

- `fuzz_h1`: httpun's client reads the server's bytes for a GET and for
  `Client_connection.request_with_string`, checking chunking invariance
  and exact equivalence between `Body.Reader.schedule_read` and
  `schedule_read_in_place` (covering the `Fixed_body` fast path).
- `fuzz_h2`: h2's client reads the server's bytes, after its SETTINGS
  frame, for a GET (checking `schedule_read` vs `schedule_read_in_place`
  and chunking invariance) and for `Client_connection.request_with_string`
  (up to 20 KiB under partial write feedback).
- `fuzz_h1_server`: httpun's server reads raw client bytes (whole, in two
  pieces, and one byte at a time), checking identical traces across
  chunkings, between `schedule_read` and `schedule_read_in_place`, and with
  `stop_between_requests`, where no read may go on past the end of a
  request, with no exceptions.
- `fuzz_h2_server`: h2's server reads raw client bytes after the HTTP/2
  preface and initial SETTINGS frame (whole, in two pieces, and one byte at
  a time), exercising early responses, large (>80 KiB) responses under
  partial write feedback, `schedule_read` vs `schedule_read_in_place`, and
  body reads, checking valid request headers, identical traces, and that
  connection-level `WINDOW_UPDATE`s never exceed `DATA` received. With
  `max_header_list_size`, no request over it may reach the handler. After a
  client's GOAWAY without an error, the request it has begun gets its
  response, and one it opens later is not handled.
- `fuzz_hpack`: HPACK decodes header blocks with both Angstrom
  `decode_headers` and direct `decode_headers_bigstring` (checking exact
  equivalence across blocks and dynamic table state), and re-encodes
  decoded headers both at fixed capacity and across dynamic table capacity
  updates. Decoders with a limit on the headers' size must refuse the
  blocks over it, and agree with the others on the rest.
- `fuzz_h2_tap`: `Navette_wire.H2_tap` fed frames (whole via `feed` and
  `feed_bigstring`, in two pieces, and one byte at a time), with varying
  `preface` and `max_block`, checking exact event-list equivalence.
- `fuzz_url`: `Navette_kit.Url` and `Navette_kit.Headers`, checking port
  range, lowercase/unbracketed host, `is_authority`/`is_target`, no
  trailing `:`, round-trip parsing, case-insensitive header lookup, and
  that parse errors never leak a secret from the URL.
- `fuzz_httpd`: `Httpd.Server` over `Vrun`, fed raw cleartext client bytes
  (HTTP/1.1, HTTP/2 prior knowledge, protocol restrictions, split input,
  and mid-run `close`), checking no exceptions, protocol enforcement, one
  host at most in an HTTP/2 request, clean termination, and zero leaked
  connections.
- `fuzz_httpd_streams`: stateful multi-stream, multi-connection fuzzer for
  `Httpd.Server` over `Vrun` (server counterpart to `fuzz_streams`),
  scripting up to 3 connections over HTTP/2 or HTTP/1.1 (`serve` and
  `serve_tls`), covering `Expect: 100-continue` and `417`, `101 Switching
  Protocols` upgrades with post-101 bytes, large (>15 KiB) `String`
  responses, streaming responses with trailers, `Body.next`/`next_slice`/
  `abort`, concurrent streams, resets, flow-control windows, control-frame
  bursts, backpressure, timeouts, and `drain`/`close`. Checks valid H2
  framing/HPACK/flow control, exact `/echo`/`/large`/`HEAD` and upgraded
  echo bytes, clean termination, and zero leaked connections or timers.
- `fuzz_client`: the whole client, over the tests' virtual runner
  (`test/vrun.ml`), with up to four requests, at once or in turn, GETs,
  POSTs (including `Expect: 100-continue`), and HTTP/1.1 `Client.upgrade`,
  reading bodies via `to_string`, `to_string ~max`, and `iter_slices`
  (including callback exceptions), over HTTP/1.1 or HTTP/2, against servers
  that answer each request with the bytes the input gives. The comment at
  the top of `fuzz_client.ml` says how the input reads.
- `fuzz_streams`: the client with many HTTP/2 streams at once, over TLS
  or in clear, against a server that the input scripts frame by frame. The
  input mixes the client's steps (up to eight requests, including large
  20 KiB `POST` strings, streaming uploads, `next`, `to_string ?max`, and
  `iter_slices` with and without callback exceptions, aborted or cancelled)
  with the server's (headers, data, trailers, resets, GOAWAY, SETTINGS,
  window updates, PINGs, frames that break the rules, closing the
  connection), and with the time that passes. The comment at the top of
  `fuzz_streams.ml` says how the input reads.
- `fuzz_happy_eyeballs`: `Httpc.Happy_eyeballs` (`is_local`,
  `is_local_name`, `interleave`, and `Make(Vrun).connect`/`connect_host`),
  scripting dual-stack DNS delays/failures, connection attempt outcomes
  (including un-cancellable late-connecting sockets), `local_only` SSRF
  filtering, and mid-flight cancellation; checks zero leaked/double-closed
  sockets, zero leaked timers, and exact reachability/filtering invariants.
- `fuzz_gunzip`: httpc's gzip decoder (`lib/gunzip.ml`), and with it
  zlib's deflate decoder, through camlzip. AFL sees the branches of the
  OCaml code only, not those of zlib, which is not instrumented. The
  output must be the same, and end the same way, whether the input comes
  at once, in two pieces or one byte at a time, and whatever the size of
  the output buffer.
- `fuzz_proxy`: httpc's proxy code (`lib/proxy.ml`), chosen by the
  input's first byte. The reader of the proxy's answer to CONNECT decides
  the same whether the answer comes at once, in two pieces or one byte at
  a time. A proxy URL that parses gives CONNECT requests whose lines hold
  no stray CR or LF; one that does not gives an error that does not quote
  its user or password. A NO_PROXY list gives the same answer whatever the
  case of the list or of the host. An input whose first byte is 192 or
  more is a SOCKS5 proxy's answers, to a client with a user and a
  password or without, for a name or an address: one byte at a time,
  the exchange decides within the longest answers' length and never sees
  bytes after an answer; at once and in two pieces, it decides the same,
  or sees bytes after an answer, which the client had not asked for yet.
  What the client sends is one of its messages, and its failures do not
  quote the password.
- `fuzz_x509`: x509 decodes the input as a certificate, in DER and in
  PEM, as DER certificates one after the other, and as a revocation list,
  a signing request and a key. What decodes is printed, encoded again,
  and validated as of a fixed time, against the CA of `tls_fixed.ml` and
  against itself. A mutation breaks the signatures: what x509 does once a
  signature verifies, it does on the seeds only.
- `fuzz_tls_client`: ocaml-tls's client (`Tls.Engine`), with its default
  suites and versions, for example.test, offering h2 and http/1.1, and
  trusting the CA of `tls_fixed.ml`. Its random bytes come from a fixed seed, so it sends the
  same hello on every run, and the input is what the server answers. The
  seeds are what ocaml-tls's server answered, in memory: TLS 1.2 and 1.3,
  RSA, ECDSA and Ed25519 certificates, an intermediate CA, finite-field
  and elliptic-curve Diffie-Hellman, a HelloRetryRequest, a request for a
  client certificate, a key update, a renegotiation. The client follows
  each to the end, an established session or the failure it should give.
  In TLS 1.2, the certificates and the key exchange come in the clear, so
  mutations reach x509's decoder and the checks of the Diffie-Hellman
  parameters made before their signature, but not what comes after it. In
  TLS 1.3, all that follows ServerHello is encrypted, and a mutation
  there fails the record's authentication: past ServerHello, the harness
  gets no further than its seeds.
- `fuzz_tls_server`: ocaml-tls's server (`Tls.Engine.server`) together with
  `Httpd.Server.ticket_cache`, across Ed25519/RSA/P256 certificates, ALPN,
  client certificate authentication, and two-connection TLS 1.3 PSK session
  resumption, checking session invariants and chunking invariance (at once,
  in two, and in pieces). Seeds are generated by `tls_seeds.exe`.
- `fuzz_tls_reader`: ocaml-tls's parsers (`Tls.Reader`), given records,
  one handshake message, or the payload of a message, as the input's
  first byte chooses. It reaches the messages of TLS 1.3 that
  `fuzz_tls_client` cannot, from seeds that `Tls.Writer` wrote.

Each checks that no exception escapes. `fuzz_client` also checks that
the run does not hang, that every request ends, that no connection or
timer is left once idle, that every header the caller gets is well
formed, and that no POST is written twice over HTTP/1.1. `fuzz_streams`
checks what the server sees: that the client keeps to the number of
streams and to the windows that the server allows, and that a request
body arrives as given. It checks what the caller gets: the response of
its own request, with a status the server sent; a body that is a prefix of
what the server sent, and that ends well only if the server ended it, with
all the bytes and the trailers; an error that says a request was not sent
only if the server refused it, or never saw it. And it checks that a
request goes on two streams at most, a POST is processed once at most, and
a body given in chunks is sent once at most. The clients'
harnesses check that the trace is the same whether the bytes come at
once, in two pieces (cut where the input's first byte says), or one byte
at a time; `fuzz_h2` also checks that every header the client gives is
well formed (httpc checks HTTP/1.1's itself). `fuzz_tls_client` checks
that a session, once established, is with a server whose chain verifies
up to the CA for example.test, with a version, a suite and a protocol
that the client offered. It checks too that the client ends the same way
whether the bytes come at once, in two pieces (cut where the input's
first byte says) or in pieces of the size the second byte says, but not
which failure it gives: the engine reads the headers of all the records
it is given before it handles any. `fuzz_x509` checks that what decodes
encodes to bytes that decode again. A failure aborts the process, which
AFL counts as a crash.

One exception is let pass, a bug not fixed yet
([mirleft/ocaml-x509#202](https://github.com/mirleft/ocaml-x509/issues/202)):
x509 1.2.0 raises `Not_found` on a reasonCode extension whose reason RFC
5280 does not assign, in a certificate or a revocation list.
`Tls.Engine.handle_tls` raises it too, as the client decodes the server's
certificates before it authenticates them. `fuzz_x509` and
`fuzz_tls_client` let it pass when the input holds reasonCode's OID
(`known_bug` in `tls_fixed.ml`), so that AFL looks for other bugs; the
inputs `bug01-reason-code*` show it.

`corpus/` holds the inputs AFL found, minimized with `afl-cmin`, and the
inputs of every bug found so far. The seeds of the harnesses of ocaml-tls
and x509 come from `tls_seeds.ml`, which writes the same ones on every
run with the same versions of the libraries (`dune exec
fuzz/tls_seeds.exe -- fuzz/corpus`), and from four
public root certificates (`root-*`). `dune runtest` replays them all.

To fuzz, with a compiler that instruments the code for AFL (the
`ocaml-option-afl` option), AFL++, and the `afl-persistent` package, with
which one process checks many inputs (without it, the harnesses still work,
hundreds of times slower):

```
dune build fuzz/fuzz_h2.exe
AFL_SKIP_CPUFREQ=1 afl-fuzz -i fuzz/corpus/h2 -o out -m none -t 2000 \
  -- _build/default/fuzz/fuzz_h2.exe
```

A crash's input replays with `_build/default/fuzz/fuzz_h2.exe FILE`,
which prints the traces that differ. AFL puts the inputs that take too long
in `hangs`, apart from the crashes: look at them too, one that never ends can
stop a whole server. The Fuzz workflow runs each harness for an hour every
day, and can be started by hand for as long as asked. It fails if AFL finds a
crash, or an input that still takes more than 30 seconds when replayed.
