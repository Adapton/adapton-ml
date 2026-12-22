"""Run all Report 030 plans against the same-host baseline and Incremental."""
import json
import os
from pathlib import Path
from statistics import median
import subprocess
import sys
import tempfile

from plans import cases


def run(binary, method, path, mode):
    lines = subprocess.check_output([binary, method, path, mode], text=True).splitlines()
    return [json.loads(line) for line in lines]


def summarize(data):
    lines = ["### Report 030 · median microseconds across 24 runs",
             "Each cell shows first demand / all edits / total. Ratios use total times.",
             "", "| Trace | Baseline | Candidate | Incremental | Base / candidate | Incremental / candidate |",
             "|---|---:|---:|---:|---:|---:|"]
    for name, methods in data.items():
        cells, totals = [], []
        for rows in methods.values():
            initial = median(r[0] for r in rows)
            edits = median(sum(r[1:]) for r in rows)
            total = median(sum(r) for r in rows)
            totals.append(total)
            cells.append(" / ".join(f"{x/1000:.2f}" for x in (initial, edits, total)))
        base, candidate, inc = totals
        lines.append(f"| {name} | " + " | ".join(cells) +
                     f" | {base/candidate:.2f}× | {inc/candidate:.2f}× |")
    return "\n".join(lines)


def main(baseline, candidate, output):
    methods = [('baseline', baseline, 'adapton'), ('candidate', candidate, 'adapton'),
               ('incremental', candidate, 'incremental')]
    data = {}
    with tempfile.TemporaryDirectory() as d:
        for name, plan, expected in cases():
            path = Path(d) / name
            plan.write(path)
            rows = data[name] = {}
            for label, binary, method in methods:
                if run(binary, method, path, 'check') != expected:
                    raise ValueError(f"{name} failed for {label}")
                rows[label] = []
            for i in range(24):
                j = i % len(methods)
                for label, binary, method in methods[j:] + methods[:j]:
                    row = run(binary, method, path, 'time')
                    if len(row) != len(expected) or min(row) < 0:
                        raise ValueError(f"Invalid sample for {name} {label}")
                    rows[label].append(row)
    Path(output).write_text(json.dumps(data) + "\n")
    summary = summarize(data)
    print(summary)
    if os.getenv('GITHUB_STEP_SUMMARY'):
        with open(os.environ['GITHUB_STEP_SUMMARY'], 'a') as f:
            print(summary, file=f)


if __name__ == '__main__':
    main(*sys.argv[1:])
