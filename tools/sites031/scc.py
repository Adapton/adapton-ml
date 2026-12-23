"""Check local SCC maintenance and compare complete sessions in CPU us."""
from statistics import median
from subprocess import check_output
import sys


def run(shape, n, seed, variant, mode):
    binary = "./count-run" if mode == "count" else "./time-run"
    k = "0" if variant == "fresh" else "6"
    args = [binary, str(n), shape, str(seed), k, mode, "sites", variant]
    rows = [list(map(int, line.split()))
            for line in check_output(args, text=True).splitlines()]
    assert len(rows) == 33 and len({tuple(r[-2:]) for r in rows[1:]}) == 32
    return rows


def compare(shape, n, seed, repeats):
    ref = run(shape, n, seed, "scc", "check")
    counts = run(shape, n, seed, "scc", "count")
    assert [r[7:] for r in counts] == [r[7:] for r in ref]
    edits = [r[-2:] for r in ref]
    assert ref[0][9] == n
    assert all(a[8] <= b[8] for a, b in zip(ref, ref[1:]))
    if shape == "ladder":
        assert [r[8] for r in ref] == list(range(1, 34))
    if shape == "redundant":
        assert all(r[8] == 1 and r[9] == n for r in ref)
        assert all(r[6] == 0 for r in counts[1:])
    if shape in ("bridge", "spare", "head", "tail", "shortcut"):
        assert all(r[9] == 0 for r in ref[1:])
    if shape == "ring":
        assert ref[1][8] == n and sum(r[9] for r in ref[1:]) == n
    variants = ["fresh", "fixed", "scc"]
    if shape == "ring":
        variants.append("split")
    times = {v: [] for v in variants}
    for i in range(repeats):
        j = (seed+i) % len(variants)
        for variant in variants[j:] + variants[:j]:
            rows = run(shape, n, seed, variant, "time")
            assert [r[-2:] for r in rows] == edits
            times[variant].append(rows[-1][0])
    return [ref[0][8], ref[-1][8], sum(r[9] for r in ref[1:]),
            sum(r[6] for r in counts[1:])] + [median(times[v]) for v in variants]


if __name__ == "__main__":
    n = int(sys.argv[1]) if len(sys.argv) > 1 else 4096
    shapes = sys.argv[2:] or "ladder redundant mixed rings ring bridge spare head tail shortcut".split()
    for shape in shapes:
        rows = [compare(shape, n, seed, 7) for seed in range(12345, 12348)]
        print("SCC", shape, n, *map(median, zip(*rows)), flush=True)
