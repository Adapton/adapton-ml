"""Hold the K=9 addresses fixed. No chunk-based panel query in this sweep."""
from pathlib import Path
from statistics import median
import csv,subprocess,hashlib
out=Path(__file__).resolve().parent
clients=['direct','peer']
levels=[6,7,8,9,10]
def run(port,kind,k,trace):
    cmd=['_build/default/scan89/sweep.exe',kind,'100000',str(k),str(seed),port,'8',case,'0',trace]
    x,data=subprocess.check_output(cmd,text=True).strip().split(':')
    assert x=='0'
    if kind=='check':return data.split('#')[0].split(';')
    t=list(map(int,data.split()))
    assert len(t)==3201 and t[0]>0 and sorted(t)==t
    return t[0],t[128],t[-1],t[-1]-t[1152]
with (out/'sweep.csv').open('w') as f:
    w=csv.writer(f)
    w.writerow('case seed K chunks mean_length max_length client trial open_us edit128_us full_us late_us'.split())
    for case in ('scope100','reach'):
        for seed in (17,42,73):
            program,cuts,edits=run('direct','check',9,'original')
            print(case,seed,hashlib.sha256(';'.join([program,cuts,edits]).encode()).hexdigest(),flush=True)
            sizes={}
            for k in levels:
                for port in clients:
                    a,b,c=run(port,'check',k,edits)
                    assert a==program and c==edits
                    limits=list(map(int,b.split(',')))+[100000]
                    sizes[k]=(len(limits)-1,100000/(len(limits)-1),max(y-x for x,y in zip(limits,limits[1:])))
            for i in range(5):
                for j,k in enumerate(levels[i:]+levels[:i]):
                    for port in clients if (i+j)%2==0 else clients[::-1]:
                        w.writerow([case,seed,k,*sizes[k],port,i,*run(port,'time',k,edits)])
                f.flush()
