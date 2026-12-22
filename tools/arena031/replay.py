"""Compare Bound, separate edge objects and inline edges in the same job."""
from pathlib import Path
import json, shutil, subprocess, sys, tempfile
sys.path.insert(0,str(Path(__file__).resolve().parents[1]/'edges031'))
from layout import blocks,change,copy_tree,dune,emit,exe,inline,layout,prepare,probes,run,save,trial
from packed import pack

variants=['bound','separate','packed']

def build(source,t,c,diagnostic):
    d=t/(c+('-audit' if diagnostic else '-clock'))
    shutil.copytree(source,d,ignore=shutil.ignore_patterns('_build'))
    if diagnostic:
        probes(d)
        replay=d/blocks/'replay.ml'
        change(replay,'else Adapton.Timing','else Adapton.Performance')
        change(replay,'in hits:=0;', 'in reset_stats(); hits:=0;')
        change(replay,'    zero();','''    let z=Adapton.stats () in
    Printf.printf "SIGNAL %d %d %d %d %d\\n" z.edge_signals z.edge_alignments
       z.readers_scanned z.repair_checks z.reevaluations;
    zero();''')
    if c!='bound':
        layout(d)
        inline(d)
    if c=='packed': pack(d,blocks,change)
    return dune(d,exe)

def check(binary,n,side,k):
    out=subprocess.check_output([binary,str(k),str(n),side,'bound','check'],text=True)
    def read(tag):
        a=[list(map(int,l.split()[1:])) for l in out.splitlines() if l.startswith(tag+' ')]
        assert len(a)==33 and all(len(v)==5 for v in a)
        return a
    return [x+y for x,y in zip(read('WORK'),read('SIGNAL'))]

def main(t,side):
    source=t/'source'
    source.mkdir()
    copy_tree(source)
    emit(source)
    prepare(source)
    clean={c:build(source,t,c,False) for c in variants}
    audit={c:build(source,t,c,True) for c in variants}
    for n in (128,512):
        for c in ['adapton']+variants:
            path=t/(c+'.json')
            trial(clean.get(c,clean['bound']),n,side,12345,
                  'adapton' if c=='adapton' else 'bound','trace',path)
            assert path.stat().st_size>100
            run('cmp',t/'adapton.json',path)
            print('MATCH',n,side,c,path.stat().st_size,flush=True)
        for seed in range(12345,12348):
            for c in variants:
                a=check(audit[c],n,side,seed)
                if c=='bound': baseline=a
                assert all(x[:4]+x[5:]==y[:4]+y[5:] for x,y in zip(a,baseline))
                save(n,side,seed,c,-1,a)
            for rep in range(12):
                j=(seed+rep)%3
                order=variants[j:]+variants[:j]
                if rep%2: order.reverse()
                for c in order:
                    save(n,side,seed,c,rep,trial(clean[c],n,side,seed,'bound','time'))

if __name__=='__main__':
    assert sys.argv[1] in ('A','B')
    with tempfile.TemporaryDirectory() as tmp: main(Path(tmp),sys.argv[1])
