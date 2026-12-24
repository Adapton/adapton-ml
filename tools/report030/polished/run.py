"""Run in the repository root after building with the report030 profile."""
from pathlib import Path
import os,subprocess,itertools,json
bin_dir=Path('_build/default/tools/report030/polished')
clients=['fresh','bespoke','general','peer']
for driver,n,w in itertools.product(['original','reach'],[10000,50000,100000],[1,8]):
    if driver=='reach' and (n!=100000 or w==1): continue
    def run(mode,seed,client):
        exe=bin_dir/('scope.exe' if w==8 else 'single.exe')
        return subprocess.check_output([exe,mode,str(n),'9',str(seed),client,str(w)],
                                       env=dict(os.environ,SCOPE_EDITS=driver))
    for seed,client in itertools.product([17,42,73],clients):
        run('check',seed,client)
    for seed in [17,42,73]:
        for i in range(4):
            for client in clients[i:]+clients[:i]:
                row=list(map(int,run('time',seed,client).split()))
                assert len(row)==129 and sorted(row)==row
                print('SCOPE',json.dumps([driver,n,w,seed,i,client,row],separators=(',',':')),flush=True)

clients=['fresh','adapton','peer']
for n in [10000,50000]:
    for seed in [12345,12346,12347]:
        def run(mode,c,i):
            return subprocess.check_output([bin_dir/'reversal.exe',mode,str(n),str(seed),str(i),c],text=True)
        for c in clients: run('check',c,0)
        for i in range(3):
            for c in clients[i:]+clients[:i]:
                values=list(map(int,run('time',c,i).split(',')[7:]))
                assert len(values)==129 and sorted(values)==values
                print('SCOPE',json.dumps(['reverse',n,0,seed,i,c,values],separators=(',',':')),flush=True)
