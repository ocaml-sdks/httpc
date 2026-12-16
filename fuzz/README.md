# Fuzzing

Harnesses for the codecs under httpc, for its gzip decoder and its proxy
code, and for the client as a whole:

- `fuzz_h1`: httpun's client reads the server's bytes for a GET.
- `fuzz_h2`: h2's client reads the server's bytes, after its SETTINGS
  frame, for a GET.
- `fuzz_hpack`: HPACK decodes header blocks, and what it decodes encodes
  and decodes back to the same headers.
- `fuzz_client`: the whole client, over the tests' virtual runner
  (`test/vrun.ml`), with up to four requests, at once or in turn, GETs
  and POSTs, over HTTP/1.1 or HTTP/2, against servers that answer each
  request with the bytes the input gives. The comment at the top of
  `fuzz_client.ml` says how the input reads.
- `fuzz_gunzip`: httpc's gzip decoder (`lib/gunzip.ml`), and with it the
  deflate decoder of `decompress` that it drives. The output must be the
  same, and end the same way, whether the input comes at once, in two
  pieces or one byte at a time, and whatever the size of the output
  buffer.
- `fuzz_proxy`: httpc's proxy code (`lib/proxy.ml`), chosen by the
  input's first byte. The reader of the proxy's answer to CONNECT decides
  the same whether the answer comes at once, in two pieces or one byte at
  a time. A proxy URL that parses gives CONNECT requests whose lines hold
  no stray CR or LF; one that does not gives an error that does not quote
  its user or password. A NO_PROXY list gives the same answer whatever the
  case of the list or of the host.

Each checks that no exception escapes. `fuzz_client` also checks that
the run does not hang, that every request ends, that no connection or
timer is left once idle, that every header the caller gets is well
formed, and that no POST is written twice over HTTP/1.1. The clients'
harnesses check that the trace is the same whether the bytes come at
once, in two pieces (cut where the input's first byte says), or one byte
at a time; `fuzz_h2` also checks that every header the client gives is
well formed (httpc checks HTTP/1.1's itself). A failure aborts the process, which AFL counts as a
crash.

`corpus/` holds the inputs AFL found, minimized with `afl-cmin`, and the
inputs of every bug found so far. `dune runtest` replays them all.

To fuzz, with a compiler that instruments the code for AFL (the
`ocaml-option-afl` option) and AFL++:

```
dune build fuzz/fuzz_h2.exe
AFL_SKIP_CPUFREQ=1 afl-fuzz -i fuzz/corpus/h2 -o out -m none -t 2000 \
  -- _build/default/fuzz/fuzz_h2.exe
```

A crash's input replays with `_build/default/fuzz/fuzz_h2.exe FILE`,
which prints the traces that differ. The Fuzz workflow runs each harness
for an hour every day, and can be started by hand for as long as asked.
