#!/bin/sh
# httpc with many requests at once over one HTTP/2 connection, small
# messages (a gRPC-like load) and downloads, against Go's net/http:
#   bench/run_h2.sh H2_CHECKOUT [DIR]
# H2_CHECKOUT is a checkout of h2 (the fork, or any commit with the same
# API): its working tree is copied into vendor/ocaml-h2 for the run
# (vendor/update.sh --h2-tree), and the copy is restored from git at the
# end. The client is built with the release profile. DIR
# receives the Go program, the server's CA, the results and the profiles
# (~/.cache/httpc-bench-h2 by default). It needs go, without any module:
# the server and the reference client use the standard library only.
# The environment may set:
# - DURATION: seconds per run, 3;
# - REPEAT: runs per line, of which the table shows the median by
#   requests/s, 1;
# - PORT: the server's in clear, 18480; with TLS on the next;
# - ONLY: a regular expression on the lines' labels ("h2 echo eio none"):
#   the others are skipped;
# - PROFILE: configurations of bench_h2.exe separated by ";", such as
#   "eio none h2 echo 100;eio none h2 echo 1000", each profiled after the
#   table: the CPU by part, with perf's LBR call stacks
#   (h2/perf_breakdown.py), and the allocations by site (BENCH_MEMPROF).
# The table gives the median run of each line, by requests/s; its
# instructions per request (user and kernel) count the whole process.
# The server runs on CPUs 2,3,6,7 and the clients on 0,1; each client is
# one thread (Go's has GOMAXPROCS=1). Latencies are those of a closed
# loop: with N requests in flight, the median is about N / (requests/s).
set -e
h2=$(realpath "$1")
root=$(cd "$(dirname "$0")/.." && pwd)
dir=${2:-${XDG_CACHE_HOME:-$HOME/.cache}/httpc-bench-h2}
mkdir -p "$dir"
dir=$(realpath "$dir")
port=${PORT:-18480}
duration=${DURATION:-3}
repeat=${REPEAT:-1}
only=${ONLY:-.}
cd "$root"

server=
cleanup() {
  [ -n "$server" ] && kill "$server" 2>/dev/null || true
  git checkout -q -- vendor/ocaml-h2
  git clean -fq vendor/ocaml-h2
}
trap cleanup EXIT INT TERM
vendor/update.sh --h2-tree "$h2"

echo "h2: $h2 at $(git -C "$h2" rev-parse --short HEAD) ($(git -C "$h2" describe --all --always 2>/dev/null))"
echo "httpc: $(git rev-parse --short HEAD); $(ocamlfind ocamlopt -version 2>/dev/null || ocamlopt -version)"
dune build --profile release -j 2 bench/h2/bench_h2.exe
(cd bench/h2/go && GOTOOLCHAIN=local GOPROXY=off GOFLAGS= go build -o "$dir/gobench" main.go)

GOMAXPROCS=4 taskset -c 2,3,6,7 "$dir/gobench" server -port "$port" -dir "$dir" \
  >"$dir/server.log" 2>&1 &
server=$!
sleep 1
kill -0 "$server"

export BENCH_PORT=$port BENCH_CA="$dir/ca.pem"
ocaml=$root/_build/default/bench/h2/bench_h2.exe
results=$dir/results.txt
# Instructions per request (perf stat), which other programs on the machine
# change much less than times: the whole process, warm-up included.
stat=
if perf stat -e instructions:u true 2>/dev/null; then stat=1; fi
: >"$results"

# run LABEL N COMMAND...: REPEAT runs, each line prefixed with the label.
run() {
  label=$1 n=$2
  shift 2
  echo "$label" | grep -Eq -- "$only" || return 0
  i=0
  while [ $i -lt "$repeat" ]; do
    if [ -n "$stat" ]; then
      line=$(taskset -c 0,1 timeout 120 perf stat -x, -o "$dir/stat.txt" \
        -e instructions:u,instructions:k -- "$@") || line="failed"
      line="$line $(awk -F, '/instructions:u/ { printf "instr_u=%s ", $1 }
        /instructions:k/ { printf "instr_k=%s", $1 }' "$dir/stat.txt")"
    else
      line=$(taskset -c 0,1 timeout 120 "$@") || line="failed"
    fi
    echo "label=$label n=$n $line" | tee -a "$results" >&2
    i=$((i + 1))
  done
}

for n in 1 10 100 1000; do
  for d in eio lwt; do
    for t in none ocaml-tls openssl; do
      run "h2 echo $d $t" $n "$ocaml" $d $t h2 echo $n "$duration"
    done
  done
  run "h2 echo go h2c" $n env GOMAXPROCS=1 "$dir/gobench" client \
    -url "http://127.0.0.1:$port" -n $n -duration "$duration" -proto h2c
  run "h2 echo go tls" $n env GOMAXPROCS=1 "$dir/gobench" client \
    -url "https://127.0.0.1:$((port + 1))" -n $n -duration "$duration" \
    -proto h2 -ca "$dir/ca.pem"
done
for n in 1 10 100; do
  for d in eio lwt; do
    run "h1 echo $d none" $n "$ocaml" $d none h1 echo $n "$duration"
  done
  run "h1 echo go h1" $n env GOMAXPROCS=1 "$dir/gobench" client \
    -url "http://127.0.0.1:$port" -n $n -duration "$duration" -proto h1
done
for n in 1 10 100; do
  for d in eio lwt; do
    for t in none ocaml-tls openssl; do
      run "h2 download $d $t" $n "$ocaml" $d $t h2 download $n "$duration"
    done
  done
  run "h2 download go h2c" $n env GOMAXPROCS=1 "$dir/gobench" client \
    -url "http://127.0.0.1:$port" -n $n -duration "$duration" -proto h2c \
    -download 1048576
done

python3 - "$results" <<'EOF'
import sys
rows = {}
order = []
for line in open(sys.argv[1]):
    label = line.split("label=", 1)[1].split(" n=", 1)[0]
    rest = line.split(" n=", 1)[1].split()
    n = int(rest[0])
    kv = dict(x.split("=", 1) for x in rest[1:] if "=" in x)
    key = (label, n)
    if key not in rows:
        rows[key] = []
        order.append(key)
    rows[key].append(kv)
for runs in rows.values():
    for r in runs:
        for k, c in (("instr_u", "kinstr_u"), ("instr_k", "kinstr_k")):
            if r.get(k, "").isdigit() and "all_reqs" in r:
                r[c] = "%.0f" % (int(r[k]) / 1000 / max(1, int(r["all_reqs"])))
cols = [("rps", "req/s"), ("p50_us", "p50 µs"), ("p99_us", "p99 µs"),
        ("cpu_us_req", "CPU µs/req"), ("kinstr_u", "user kinstr/req"),
        ("kinstr_k", "kernel kinstr/req"), ("minor_w_req", "minor w/req"),
        ("major_w_req", "major w/req"), ("minor_gcs", "minor GCs"),
        ("major_gcs", "major GCs"), ("alloc_B_req", "Go B/req")]
print()
print("| workload | client | TLS | N | " + " | ".join(c[1] for c in cols) + " |")
print("|---|---|---|---:|" + "---:|" * len(cols))
for key in order:
    runs = [r for r in rows[key] if "rps" in r]
    if not runs:
        w = key[0].split()
        print("| %s %s | %s | %s | %d | failed |" % (w[0], w[1], w[2], w[3], key[1])
              + " |" * (len(cols) - 1))
        continue
    runs.sort(key=lambda r: float(r["rps"]))
    r = runs[len(runs) // 2]
    if r.get("errors", "0") != "0":
        r["rps"] += " (%s errors)" % r["errors"]
    w = key[0].split()
    print("| %s %s | %s | %s | %d | " % (w[0], w[1], w[2], w[3], key[1])
          + " | ".join(r.get(c[0], "") for c in cols) + " |")
EOF

# The profiles.
echo "$PROFILE" | tr ';' '\n' | while read -r config; do
  [ -n "$config" ] || continue
  echo
  echo "== $config: CPU by part"
  # shellcheck disable=SC2086
  perf record -q -F 2999 --call-graph lbr -o "$dir/perf.data" -- \
    taskset -c 0,1 "$ocaml" $config 5 2>/dev/null
  perf script -i "$dir/perf.data" 2>/dev/null |
    python3 "$root/bench/h2/perf_breakdown.py"
  rm -f "$dir/perf.data"
  echo
  echo "== $config: allocations by site"
  # shellcheck disable=SC2086
  BENCH_MEMPROF=1 taskset -c 0,1 "$ocaml" $config 3
done
