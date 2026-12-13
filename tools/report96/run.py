#!/usr/bin/env python3
"""Hazel report 96's measurements: report 92's bench in adapton-rs (Rust) and in adapton-ml (OCaml), on one machine,
the builds interleaved within each round, so that every ratio compares runs made minutes apart on the same CPU.

  python3 tools/report96/run.py --arm rust=../adapton-rs/target/release/report92 \\
      --arm ocaml=_build/default/bin/report92.exe [--arm NAME=PATH[,ENV=VALUE...]] [--quick] --out out/report96

Each arm is a bench binary and, optionally, environment variables for it (for example an OCaml build run with a bigger
minor heap: --arm ocaml-s4M=_build/default/bin/report92.exe,OCAMLRUNPARAM=s=4M). Three experiments:

  demand  each size at two levels K, the first chunk, a tenth, the whole output and the minimum element; the first run,
          then removals each repaired in scratch from it
  ksweep  100,000 elements, K from 6 to 16, the first chunk and the whole output
  mem     removals kept one after another (100), time and resident memory after each

Every result is checked by the bench against a sort from scratch. Writes one JSON line per run to OUT/runs.jsonl
(tagged with experiment, arm and round) and the setup to OUT/run.json."""
import argparse, json, os, platform, random, subprocess, sys, time

ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
ap.add_argument("--arm", action="append", required=True)
ap.add_argument("--quick", action="store_true")
ap.add_argument("--rounds", type=int)
ap.add_argument("--out", required=True)
ap.add_argument("--only", help="comma-separated experiments")
a = ap.parse_args()

ARMS = []
for s in a.arm:
    name, rest = s.split("=", 1)
    path, *envs = rest.split(",")
    ARMS.append((name, os.path.abspath(path), dict(e.split("=", 1) for e in envs)))

STICKY = 8
if a.quick:
    DEMAND = [(3000, [4, 6]), (20000, [8, 10])]; KSWEEP = (20000, [6, 8, 10]); MEM = [(20000, 8, ["plain", "one", "all"])]
    REMOVALS, KEPT, ROUNDS = 10, 20, a.rounds or 1
else:
    DEMAND = [(50000, [10, 12]), (100000, [12, 14]), (500000, [12, 16]), (1000000, [12, 16])]
    KSWEEP = (100000, [6, 8, 10, 12, 14, 16]); MEM = [(100000, 12, ["plain", "one", "all"]), (1000000, 12, ["one", "all"])]
    REMOVALS, KEPT, ROUNDS = 30, 100, a.rounds or 3
ONLY = set(a.only.split(",")) if a.only else {"demand", "ksweep", "mem"}

def at(n, count, rnd): return "at:" + ",".join(map(str, sorted(random.Random(1000 * rnd + n).sample(range(1, n), count))))
def kept(n, count, rnd): return "at:" + ",".join(map(str, random.Random(7000 * rnd + n).sample(range(1, n), count)))

def jobs(rnd):
    out = []
    if "demand" in ONLY:
        for n, ks in DEMAND:
            p = at(n, REMOVALS, rnd)
            for k in ks:
                for d in ("one", "frac:0.1", "all"):
                    out.append(("demand", ["demand", n, k, d, STICKY, rnd, p]))
                out.append(("demand", ["min", n, k, STICKY, rnd, p]))
    if "ksweep" in ONLY:
        n, ks = KSWEEP
        p = at(n, REMOVALS, rnd)
        for k in ks:
            for d in ("one", "all"):
                out.append(("ksweep", ["demand", n, k, d, STICKY, rnd, p]))
    if "mem" in ONLY:
        for n, k, arms in MEM:
            p = kept(n, KEPT, rnd)
            for arm in arms:
                out.append(("mem", ["mem", arm, n, k, STICKY, rnd, p]))
    return out

def run(path, env, args):
    t = time.time()
    r = subprocess.run([path, *map(str, args)], capture_output=True, text=True, env={**os.environ, **env})
    if r.returncode:
        return {"ok": False, "wrong": True, "err": r.stderr[-800:], "args": list(map(str, args))}
    row = json.loads(r.stdout.strip().splitlines()[-1])
    row["seconds"] = round(time.time() - t, 2)
    return row

def sh(c):
    try: return subprocess.run(c, shell=True, capture_output=True, text=True).stdout.strip()
    except Exception: return ""

os.makedirs(a.out, exist_ok=True)
info = {"arms": [{"name": n, "path": p, "env": e} for n, p, e in ARMS], "quick": a.quick, "rounds": ROUNDS, "removals": REMOVALS, "kept": KEPT,
        "sticky_above": STICKY, "demand": DEMAND, "ksweep": KSWEEP, "mem": MEM, "machine": sh("lscpu | grep 'Model name' | sed 's/.*: *//'") or platform.processor(),
        "cpus": os.cpu_count(), "started": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())}
json.dump(info, open(os.path.join(a.out, "run.json"), "w"), indent=1)
bad = total = 0
with open(os.path.join(a.out, "runs.jsonl"), "w") as f:
    for rnd in range(ROUNDS):
        for i, (exp, args) in enumerate(jobs(rnd)):
            # interleaved: each job runs every arm before the next job, the arms' order rotated job by job
            order = ARMS[i % len(ARMS):] + ARMS[:i % len(ARMS)]
            for name, path, env in order:
                row = run(path, env, args)
                row.update(exp=exp, arm=name, rnd=rnd, args=list(map(str, args)))
                total += 1
                if not row.get("ok") or row.get("wrong"):
                    bad += 1
                    print("WRONG", name, args, row.get("err", ""), flush=True)
                f.write(json.dumps(row) + "\n"); f.flush()
        print(f"round {rnd + 1} of {ROUNDS} done: {total} runs, {bad} wrong", flush=True)
info["finished"] = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()); info["runs"] = total; info["wrong"] = bad
json.dump(info, open(os.path.join(a.out, "run.json"), "w"), indent=1)
sys.exit(1 if bad else 0)
