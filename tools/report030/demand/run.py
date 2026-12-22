"""Run the fixed Report 027 edit stream and rotate each starting position."""
import json
import subprocess
import sys

clients = ['fresh', 'adapton', 'incremental', 'structural']
exe = '_build/default/tools/report030/demand/demand.exe'
for demand in sys.argv[1:] or ['first', '10', '25', '50', '100']:
    for seed in range(12345, 12352):
        for rep in range(-1, len(clients)):
            start = (seed + rep) % len(clients)
            for c in clients[start:] + clients[:start]:
                mode = 'check' if rep < 0 else 'time'
                row = list(map(int, subprocess.check_output([exe, str(seed), demand, c, mode]).split()))
                assert len(row) == 129 and row == sorted(row) and row[0] > 0
                if rep >= 0:
                    print('DEMAND', json.dumps(['ml', demand, seed, rep, c, row],
                                               separators=(',', ':')), flush=True)
