"""Three headline series, with construction and repair charged separately."""
from collections import defaultdict
import json
from statistics import median
import sys

rows = defaultdict(lambda: defaultdict(lambda: defaultdict(list)))
for line in sys.stdin:
    if line.startswith('TIMES '):
        case, n, env, seed, rep, client, values = json.loads(line[6:])
        rows[case, n, env][client][seed].append(values)

labels = {'first':'mergeSort first chunk', 'sort':'mergeSort full',
          'single':'Scope 1', 'scope':'Scope 8', 'reversal':'Reversal'}
assert len(rows) == 8
for phase, metric in [('Session', lambda x:x[-1]), ('Opening', lambda x:x[0]),
                      ('Repairs', lambda x:x[-1]-x[0])]:
    print(f'\n### {phase} in milliseconds\n')
    print('| Workload | Size | Runtime | Adapton | Adapton Standing Demand | JSI |')
    print('|---|---:|---|---:|---:|---:|')
    for (case, n, env), clients in rows.items():
        def measure(client):
            runs = clients[client]
            assert len(runs)==3 and all(len(a)==len(clients) for a in runs.values())
            return median(median(metric(x) for x in a) for a in runs.values()) / 1000
        ref = {'first':'structural', 'sort':'incremental'}.get(case,'peer')
        ordinary = ['general','bespoke'] if case in ('scope','single') else ['adapton']
        for base in ordinary:
            label = labels[case]+(' '+base.title() if len(ordinary)>1 else '')
            print(f'| {label} | {n:,} | {env} | {measure(base):.3f} | '
                  f'{measure("standing"):.3f} | {measure(ref):.3f} |')
print('\nThree seeds, rotating all clients per seed. Charge 128 edits. '
      'Scope rows of the same width share the same Standing and JSI runs. '
      'JSI uses structural cutoffs for the first chunk and physical equality elsewhere. '
      'Fresh, the matched fixed graph and both JSI sort policies are in the raw log.')
