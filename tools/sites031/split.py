"""One large ring, opening plus 32 deletions. CPU times in microseconds."""
from statistics import median
from subprocess import check_output

variants = ["fresh", "fixed", "split"]


def run(n, seed, variant, mode):
    binary = "./count-run" if mode == "count" else "./time-run"
    k = "0" if variant == "fresh" else "6"
    args = [binary, str(n), "ring", str(seed), k, mode, "sites", variant]
    rows = [list(map(int, line.split()))
            for line in check_output(args, text=True).splitlines()]
    assert len(rows) == 33 and len({tuple(r[-2:]) for r in rows[1:]}) == 32
    return rows


for n in [4096, 16384, 32768]:
    sessions = []
    for seed in [12345, 12346, 12347]:
        reference = run(n, seed, "fresh", "check")
        edges = [r[-2:] for r in reference]
        for variant in variants[1:]:
            checked = run(n, seed, variant, "check")
            counted = run(n, seed, variant, "count")
            assert [r[7:] for r in counted] == [r[7:] for r in checked]
            assert [r[7] for r in counted] == [r[7] for r in reference]
            assert [r[-2:] for r in counted] == edges
            assert counted[0][8] == 1 and counted[1][6] == n
            assert (counted[1][8] > 1) == (variant == "split")
            print("WORK", n, seed, variant, counted[1][8],
                  sum(r[6] for r in counted[1:]), flush=True)
        times = {v: [] for v in variants}
        for i in range(7):
            start = (seed+i) % 3
            for variant in variants[start:] + variants[:start]:
                rows = run(n, seed, variant, "time")
                assert [r[-2:] for r in rows] == edges
                times[variant].append([r[0] for r in rows])
        traces = {v: list(map(median, zip(*times[v]))) for v in variants}
        for variant in variants:
            print("TRACE", n, seed, variant, *traces[variant], flush=True)
        sessions.append([traces[v][-1] for v in variants])
        # First edit after which split stays strictly ahead. 33 means never.
        for baseline in variants[:2]:
            lost = [i for i, (a, b) in enumerate(zip(traces["split"], traces[baseline]))
                    if a >= b]
            print("CROSS", n, seed, baseline, 1 + max(lost, default=-1))
    print("SESSION", n, *map(median, zip(*sessions)), flush=True)
