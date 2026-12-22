"""Run at the repository root. One process per trace, correctness before timing."""
import itertools, json, subprocess
exe='_build/default/tools/report030/quickhull/hull.exe'
seeds=[12345,12346,12347]
for n,dist,schedule in itertools.product([10000,50000],['gaussian','disk'],['pivot','target']):
    clients=['fresh','isolate','ordinary','fresh-read','isolate-read','ordered','twice']
    def run(seed,c,mode):
        use='ordinary' if c in clients[:3] else 'readback'
        cmd=[exe,str(seed),str(n),dist,'7',c.split('-')[0],mode,'pivot',use,schedule]
        return list(map(int,subprocess.check_output(cmd,text=True).split()))
    for seed in seeds:
        checks={c:run(seed,c,'check') for c in clients+['watch']}
        _,changed,stale=checks['watch']
        assert all(checks[c]==[33,changed,0] for c in clients)
        assert stale==changed+1
        if schedule=='target': assert changed>=16
        print('QCHECK',json.dumps([n,dist,schedule,seed,changed,stale]),flush=True)
    for seed in seeds:
        for i in range(len(clients)):
            for c in clients[i:]+clients[:i]:
                row=run(seed,c,'time')
                assert len(row)==33 and sorted(row)==row and row[0]>0
                print('QTIME',json.dumps([n,dist,schedule,seed,i,c,row],separators=(',',':')),flush=True)
