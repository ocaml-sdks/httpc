# Fuzzing

Three harnesses, for the codecs under httpc:

- `fuzz_h1`: httpun's client reads the server's bytes for a GET.
- `fuzz_h2`: h2's client reads the server's bytes, after its SETTINGS
  frame, for a GET.
- `fuzz_hpack`: HPACK decodes header blocks, and what it decodes encodes
  and decodes back to the same headers.

Each checks that no exception escapes. The clients' harnesses check that
the trace is the same whether the bytes come at once, in two pieces (cut
where the input's first byte says), or one byte at a time; `fuzz_h2` also
checks that every header the client gives is well formed (httpc checks
HTTP/1.1's itself). A failure aborts the process, which AFL counts as a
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
