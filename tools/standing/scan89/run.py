import csv,hashlib,subprocess,gzip,json
from pathlib import Path
root=Path(__file__).resolve().parent
base=root.parent/'tools/standing/editor89'
with (root/'times.csv').open('w') as tf,(root/'profile.csv').open('w') as pf:
    times,prof=csv.writer(tf),csv.writer(pf)
    times.writerow('case seed client trial kernel opening_us full_us late_us checksum'.split())
    prof.writerow('case seed client trial scans slots downstream_slots exports overrides leaves joins scan_s repair_s panel_s'.split())
    for case in ('scope100','reach','single','scope'):
        expected={}
        for line in gzip.open(base/(case+'.log.gz'),'rt'):
            if line.startswith('OBS '):
                _,rt,s,p,x,_=json.loads(line[4:])
                expected[s,int(p)]=x
        for seed in (17,42,73):
            def run(kind,port,mode):
                exe='single' if case=='single' else 'scope'
                args=['_build/default/scan89/'+kind+exe+'.exe',mode,'100000' if case in ('scope100','reach') else '50000','9',str(seed),port,'1' if case=='single' else '8',case,'9']
                r=subprocess.run(args,check=True,capture_output=True,text=True)
                checksum,data=r.stdout.strip().split(':')
                assert int(checksum)==expected[seed,9]
                if mode=='check':
                    return data.split('#')[0]
                t=list(map(int,data.split()))
                assert len(t)==3201 and t==sorted(t)
                if kind=='diag':
                    counters=r.stderr.split()
                    assert len(counters)==10 and int(counters[0])==int(counters[5])>=3200
                    return counters
                return t[0],t[-1],t[-1]-t[1152],checksum
            clients=['direct','hybrid','peer']
            ref=run('base','direct','check')
            for client in clients:
                for kind in ('fast','diag'):
                    assert run(kind,client,'check')==ref
            print(case,seed,hashlib.sha256(ref.encode()).hexdigest(),flush=True)
            for i in range(3):
                for client in clients:
                    prof.writerow([case,seed,client,i,*run('diag',client,'time')])
            for i in range(6):
                for j,client in enumerate(clients[i%3:]+clients[:i%3]):
                    for kind in (('base','fast') if (i+j)%2==0 else ('fast','base')):
                        times.writerow([case,seed,client,i,kind,*run(kind,client,'time')])
            tf.flush()
            pf.flush()
