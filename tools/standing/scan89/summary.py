from pathlib import Path
import csv
from statistics import median as med
root=Path(__file__).resolve().parent
def load(name):
    with (root/name).open() as f:return list(csv.DictReader(f))
def center(rows,fn):
    return med(med(fn(r) for r in rows if int(r['seed'])==s) for s in [17,42,73])
profile=load('profile.csv')
times=load('times.csv')
assert len(profile)==108 and len(times)==432
with (root/'summary.csv').open('w') as f:
    w=csv.writer(f)
    w.writerow('case client scan_pct scans_per_edit slots_per_edit downstream_slot_pct exports_per_edit joins_per_edit old_open_ms new_open_ms old_full_ms new_full_ms full_change_pct old_late_ms new_late_ms late_change_pct'.split())
    for case in ['single','scope','scope100','reach']:
        for client in ['direct','hybrid','peer']:
            rows=[r for r in profile if r['case']==case and r['client']==client]
            def ratio(a,b):return center(rows,lambda r:100*float(r[a])/float(r[b]))
            def rate(k):return center(rows,lambda r:int(r[k])/3200)
            def pair(k):
                return [center([r for r in times if r['case']==case and r['client']==client and r['kernel']==kernel],lambda r:int(r[k])/1000) for kernel in ('base','fast')]
            def phase(k):
                a,b=pair(k)
                return a,b,100*(b/a-1)
            values=[ratio('scan_s','repair_s'),rate('scans'),rate('slots'),ratio('downstream_slots','slots'),rate('exports'),rate('joins'),*pair('opening_us'),*phase('full_us'),*phase('late_us')]
            w.writerow([case,client,*[round(x,3) for x in values]])
if (root/'sweep.csv').exists():
    sweep=load('sweep.csv')
    assert len(sweep)==300
    with (root/'levels.csv').open('w') as f:
        w=csv.writer(f)
        w.writerow('case client K chunks mean_slots max_slots open_ms edit128_ms full_ms late_ms'.split())
        for case in ['scope100','reach']:
            for client in ['direct','peer']:
                for k in range(6,11):
                    rows=[r for r in sweep if r['case']==case and r['client']==client and int(r['K'])==k]
                    assert len(rows)==15
                    w.writerow([case,client,k,*[round(center(rows,lambda r:float(r[n])/(1000 if n.endswith('_us') else 1)),3) for n in ['chunks','mean_length','max_length','open_us','edit128_us','full_us','late_us']]])
if (root/'deep.csv').exists():
    rows=load('deep.csv')
    assert len(rows)==144
    with (root/'deep-levels.csv').open('w') as f:
        w=csv.writer(f)
        w.writerow('case client K chunks mean_slots max_slots open_ms edit128_ms full_ms late_ms'.split())
        for case in ['scope100','reach']:
            for client in ['direct','peer']:
                for k in [5,6]:
                    rs=[r for r in rows if r['case']==case and r['client']==client and int(r['K'])==k]
                    assert len(rs)==18
                    w.writerow([case,client,k,*[round(center(rs,lambda r:float(r[n])/(1000 if n.endswith('_us') else 1)),3) for n in ['chunks','mean_length','max_length','open_us','edit128_us','full_us','late_us']]])
