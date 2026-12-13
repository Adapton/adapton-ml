#!/usr/bin/env python3
"""Agreement with adapton-rs: report 92's bench, here and in adapton-rs, on the same inputs, and every number that is
not a timing compared: the chunks, the graph's nodes, the input tree's shape, the demanded prefix, and for each removal
the thunks run fresh, the thunks re-evaluated, the elements sorted in leaves and the elements merged. Equal counts mean
the OCaml engine and sort did the same work as the Rust ones, thunk for thunk. Every result must also be right (checked
by each bench against a sort from scratch).

  python3 tools/agree.py --rust ../adapton-rs/target/release/report92      # after `dune build` here
  python3 tools/agree.py --rust ../adapton-rs/target/release/report92 --history   # both in history mode

Timings are printed beside, for interest only (one run each, at small sizes)."""
import argparse, json, os, random, statistics, subprocess, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
ap.add_argument("--rust", required=True, help="adapton-rs's report92 binary")
ap.add_argument("--ocaml", default=os.path.join(ROOT, "_build", "default", "bin", "report92.exe"))
ap.add_argument("--history", action="store_true", help="both engines in history mode (ADAPTON_HISTORY=1)")
a = ap.parse_args()

SAME = ["ok", "wrong", "chunks", "nodes", "leaves", "depth", "root_left", "dlevel", "delems", "counts"]
def at(n, count): return "at:" + ",".join(map(str, sorted(random.Random(7).sample(range(1, n), count))))
def run(b, args):
    env = {**os.environ, "ADAPTON_HISTORY": "1" if a.history else "0"}
    r = subprocess.run([b, *map(str, args)], capture_output=True, text=True, env=env)
    if r.returncode: return {"ok": False, "err": r.stderr[-600:]}
    return json.loads(r.stdout.strip().splitlines()[-1])

jobs = []
for n, k, sa in ((3000, 4, 8), (3000, 6, 8), (3000, 8, 8), (20000, 10, 8), (50000, 12, 8)):
    p = at(n, 30)
    for d in ("one", "frac:0.1", "frac:0.25", "all"):
        jobs.append((f"n{n} K{k} {d}", ["demand", n, k, d, sa, 0, p]))
    jobs.append((f"n{n} K{k} min", ["min", n, k, sa, 0, p]))
jobs.append(("n300 K3 all, sticky K+3", ["demand", 300, 3, "all", 3, 0, at(300, 100)]))

bad = 0
print(f"{'':28} {'agree':6} {'first run, ms':>18} {'median repair, us':>20}")
print(f"{'':28} {'':6} {'OCaml':>9}{'Rust':>9} {'OCaml':>10}{'Rust':>10}")
for label, args in jobs:
    o, r = run(a.ocaml, args), run(a.rust, args)
    diff = [f for f in SAME if o.get(f) != r.get(f)]
    good = not diff and o.get("ok") and not o.get("wrong")
    bad += not good
    med = lambda x: statistics.median(x["repair_us"]) if x.get("repair_us") else float("nan")
    print(f"{label:28} {'yes' if good else 'NO':6} {o.get('build', 0) / 1000:9.1f}{r.get('build', 0) / 1000:9.1f} {med(o):10.0f}{med(r):10.0f}"
          + ("" if good else f"   differs: {diff} {o.get('err', '')}{r.get('err', '')}"), flush=True)
print(f"{len(jobs)} runs, {'history' if a.history else 'performance'} mode, {bad} disagree or wrong")
sys.exit(1 if bad else 0)
