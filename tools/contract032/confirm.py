"""Balanced confirmation after run.py has checked both built clients."""
from pathlib import Path
import json, subprocess, sys
base=Path(sys.argv[1]).resolve()
with open(sys.argv[2]) as f:
    prior=[json.loads(line) for line in f]
assert len(prior)==378
for job in ('sort100','sort10','quad','matrix','reverse','disk','gaussian','general','bespoke'):
    samples=[(seed,v) for j,seed,i,v,x in prior if j==job and i==-1]
    seeds=sorted({s for s,v in samples})
    assert len(seeds)==3 and set(samples)=={(s,v) for s in seeds for v in ['stock','installed']}
    for i in range(24):
        for k in range(3):
            seed=seeds[(k+i)%3]
            for v in ['stock','installed'][::1 if (seed+i)%2 else -1]:
                cmd={'sort100':'demand S 100 adapton time','sort10':'demand S 10 adapton time',
                     'quad':'quad S 100000 uniform adapton time','matrix':'matrix S 128 A adapton time',
                     'reverse':'reversal time 50000 S 0 adapton',
                     'disk':'hull S 10000 disk 7 isolate time pivot ordinary pivot',
                     'gaussian':'hull S 10000 gaussian 7 isolate time pivot ordinary pivot',
                     'general':'scope time 50000 9 S general 8','bespoke':'scope time 50000 9 S bespoke 8'}[job]
                exe,*args=cmd.replace('S',str(seed)).split()
                out=subprocess.check_output([base/v/exe,*args],text=True)
                a=list(map(int,out.split(',')[7:] if exe=='reversal' else out.split()))
                if exe not in ['reversal','scope']:a=[round(x/1000) for x in a]
                assert len(a)==(33 if exe in ('hull','matrix') else 129) and a==sorted(a)
                print(json.dumps([job,seed,i,v,[a[0],a[-1]]]),flush=True)
