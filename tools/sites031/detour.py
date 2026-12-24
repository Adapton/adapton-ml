"""Compare local Tarjan with and without bounded replacement-path searches."""
from statistics import median
import sys
from scc import run


def compare(shape, n, seed):
    variants = ["scc", "detour"]
    base, trial = [run(shape, n, seed, v, "check") for v in variants]
    for i, (a, b) in enumerate(zip(base, trial, strict=True)):
        assert a[1:9] == b[1:9] and a[-2:] == b[-2:]
        assert b[9] in (0, a[9])
        if shape == "paired":
            assert b[8] == 1+i//2
            if i and i%2 == 0:
                assert b[9] > 0
        if shape == "redundant" and i and n == 4096:
            assert b[9] == 0
    timing = {v: [] for v in variants}
    for i in range(8):
        for v in variants[::1 if (i+seed)%2 else -1]:
            rows = run(shape, n, seed, v, "time")
            assert [r[8:] for r in rows] == [r[8:] for r in (base if v=="scc" else trial)]
            timing[v].append(rows[-1][0])
    return [sum(r[9] for r in rows[1:]) for rows in (base, trial)] + [
        median(timing[v]) for v in variants]


if __name__ == "__main__":
    n = int(sys.argv[1]) if len(sys.argv)>1 else 4096
    for shape in sys.argv[2:] or "redundant paired ladder mixed rings ring bridge spare head tail shortcut".split():
        results = [compare(shape, n, seed) for seed in range(12345, 12348)]
        print(shape, n, *map(median, zip(*results)), flush=True)
