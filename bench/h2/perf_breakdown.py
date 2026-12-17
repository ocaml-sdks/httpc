#!/usr/bin/env python3
"""The CPU of a `perf record --call-graph lbr` run of bench_h2.exe, by part:
    perf script -i perf.data | python3 perf_breakdown.py
(DWARF unwinding gives no stack for most samples of OCaml 5 code; LBR's
call stacks are right near the leaf, which is all that is used here, and
stale at the bottom.)
Each sample goes to:
- GC, when the collector is anywhere in its stack (minor or major);
- kernel, when it was taken in the kernel;
- otherwise the part of its innermost frame (h2, hpack, httpc's Connection,
  ...), or, for code shared by all (Stdlib, Angstrom, Faraday, Psq, libc,
  the runtime outside the GC), the part of the first caller that has one.
It prints the parts, then for each its modules, the functions (the first frame of the
part, from the inside) that take the most, and the shared code each part
spends its time in."""
import collections
import re
import sys

GC_FRAMES = re.compile(
    r"^(caml_empty_minor_heap|caml_stw_empty_minor_heap|caml_minor_collection"
    r"|caml_major_collection_slice|major_collection_slice|caml_finish_major_cycle"
    r"|caml_do_opportunistic_major_slice|oldify_|do_some_marking|mark_slice"
    r"|caml_darken|pool_sweep|caml_sweep|sweep_|caml_scan_stack|caml_scan_roots"
    r"|caml_do_roots|caml_do_local_roots|caml_shared_try_alloc|try_update_object_header"
    r"|caml_final_|custom_finalize|caml_ba_finalize|ephe_|caml_collect|mark_stack"
    r"|caml_alloc_small_dispatch|caml_poll_gc_work|caml_major_|caml_empty_mark_stack"
    r"|realloc_mark_stack|caml_redarken|cycle_all_domains|stw_cycle|caml_try_run_on_all_domains)"
)

# The first component of a symbol, or a group of them, to a part.
PARTS = [
    (r"^Hpack\.", "hpack"),
    (r"^H2\.", "h2"),
    (r"^Httpc\.(Connection|H2_tap)\.", "httpc Connection"),
    (r"^Httpc\.Client\.", "httpc Client"),
    (r"^Httpc\.", "httpc, other"),
    (r"^Httpc_(eio|lwt)(_ssl)?\.", "httpc's driver"),
    (r"^(Eio|Eio_linux|Eio_posix|Eio_unix|Eio_utils|Uring|Iomux|Eio_main)\.", "Eio"),
    (r"^(Lwt|Lwt_(?!dllist)[a-z_]+)\.", "Lwt"),
    (r"^Httpun", "httpun"),
    (r"^(Tls|Mirage_crypto|Eio_ssl|Ssl|Lwt_ssl|Tls_eio)", "TLS"),
    (r"^Dune\.exe\.Bench_h2\.|^Dune__exe__Bench_h2", "the benchmark"),
]
PARTS = [(re.compile(p), n) for p, n in PARTS]
TLS_DSO = re.compile(r"libcrypto|libssl")


def part_of(sym, dso):
    if TLS_DSO.search(dso):
        return "TLS"
    for p, n in PARTS:
        if p.search(sym):
            return n
    return None


def shared_name(sym, dso):
    """Where shared code comes from, for the second table."""
    if sym.startswith("caml") or sym in ("[unknown]",):
        return "OCaml runtime" if "bench" in dso or sym.startswith("caml") else sym
    m = re.match(r"^([A-Z][A-Za-z0-9_]*(\.[A-Z][A-Za-z0-9_]*)?)\.", sym)
    if m:
        top = m.group(1)
        return top if top.startswith("Stdlib") else top.split(".")[0]
    if "libc" in dso:
        return "libc"
    return "runtime/other"


FRAME = re.compile(r"^\s*([0-9a-f]+)\s+(.*?)\s+\((.*)\)$")


def strip(sym):
    sym = re.sub(r"\+0x[0-9a-f]+$", "", sym)
    return sym


def samples(f):
    frames = []
    period = 1
    for line in f:
        line = line.rstrip("\n")
        if not line.strip():
            if frames:
                yield period, frames
            frames = []
            continue
        if not line.startswith((" ", "\t")):
            # comm pid [cpu] time: period event:
            m = re.search(r":\s+(\d+)\s+\S+:\s*$", line)
            period = int(m.group(1)) if m else 1
            continue
        m = FRAME.match(line)
        if m:
            addr, sym, dso = m.groups()
            frames.append((addr, strip(sym), dso))
    if frames:
        yield period, frames


def main():
    total = 0
    by_part = collections.Counter()
    fun = collections.defaultdict(collections.Counter)
    mod = collections.defaultdict(collections.Counter)
    via = collections.defaultdict(collections.Counter)
    for period, frames in samples(sys.stdin):
        total += period
        addr, sym, dso = frames[0]
        if any(GC_FRAMES.search(s) for _, s, _ in frames):
            part, f = "GC", sym
        elif addr.startswith("ffff") or "kernel" in dso:
            # The first OCaml or C frame above the kernel.
            user = next((s for a, s, d in frames if not a.startswith("ffff") and "kernel" not in d), "?")
            part, f = "kernel", user
        else:
            part, f = None, None
            for a, s, d in frames:
                p = part_of(s, d)
                if p:
                    part, f = p, s
                    break
            if part is None:
                part, f = "unattributed", sym
            elif f != sym:
                via[part][shared_name(sym, dso)] += period
        by_part[part] += period
        fun[part][f] += period
        mod[part][".".join(f.split(".")[:2]) if "." in f else f] += period
    print("%-18s %6s" % ("part", "share"))
    for p, v in by_part.most_common():
        print("%-18s %5.1f%%" % (p, 100.0 * v / total))
    print()
    for p, v in by_part.most_common():
        print("== %s (%.1f%%)" % (p, 100.0 * v / total))
        if len(mod[p]) > 1:
            print("   by module: " + ", ".join(
                "%s %.1f%%" % (k, 100.0 * w / total) for k, w in mod[p].most_common(8)))
        for f, w in fun[p].most_common(12):
            print("   %5.1f%%  %s" % (100.0 * w / total, f))
        if via[p]:
            print("   in shared code: " + ", ".join(
                "%s %.1f%%" % (k, 100.0 * w / total) for k, w in via[p].most_common(6)))


main()
