"""Run each full trace in a clean process on the same runner."""
import itertools
import json
import subprocess
import sys

kind = sys.argv[1]
sizes, cases = {
    'matrix': ([128, 256, 512], ['A', 'B']),
    'quad': ([100000, 200000, 300000, 500000, 1000000], ['uniform', 'clustered']),
}[kind]
clients = ['fresh', 'adapton', 'peer']
exe = f'_build/default/tools/report030/blocks/{kind}.exe'
for size, case, seed in itertools.product(sizes, cases, range(12345, 12348)):
    for rep in range(-1, 3):
        for j in range(3):
            client = clients[(seed + j + rep) % 3]
            mode = 'check' if rep < 0 else 'time'
            result = subprocess.check_output([exe, str(seed), str(size), case, client, mode])
            ns = list(map(int, result.split()))
            assert len(ns) == (33 if kind == 'matrix' else 129)
            assert all(b >= a for a,b in zip(ns, ns[1:]))
            if rep >= 0:
                print(kind.upper(), json.dumps([size, case, seed, rep, client, ns],
                                               separators=(',', ':')), flush=True)
