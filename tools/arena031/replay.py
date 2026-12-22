"""Compare Bound, separate edge objects and inline edges in the same job."""
from pathlib import Path
import json, shutil, subprocess, sys, tempfile
sys.path.insert(0,str(Path(__file__).resolve().parents[1]/'edges031'))
from layout import blocks,change,copy_tree,dune,emit,exe,inline,layout,prepare,probes,run,save,trial
from packed import pack

variants=['bound','separate','packed']

def build(source,t,c,diagnostic,specialize=None,separate=None):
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
    if c in ('packed','direct'): pack(d,blocks,change)
    if c=='direct': specialize(d/'src/engine.ml')
    if c=='unrolled': separate(d/'src/engine.ml')
    binary=dune(d,exe)
    if specialize and not diagnostic:
        print('SIZE',c,(d/'src/engine.ml').stat().st_size,binary.stat().st_size,flush=True)
    return binary

def check(binary,n,side,k):
    out=subprocess.check_output([binary,str(k),str(n),side,'bound','check'],text=True)
    def read(tag):
        a=[list(map(int,l.split()[1:])) for l in out.splitlines() if l.startswith(tag+' ')]
        assert len(a)==33 and all(len(v)==5 for v in a)
        return a
    return [x+y for x,y in zip(read('WORK'),read('SIGNAL'))]

def main(t,side,specialize=None,separate=None):
    clients=variants if specialize is None else variants+['direct']
    if separate is not None:
        clients=['separate','unrolled','packed','direct']
    source=t/'source'
    source.mkdir()
    copy_tree(source)
    emit(source)
    prepare(source)
    clean={c:build(source,t,c,False,specialize,separate) for c in clients}
    audit={c:build(source,t,c,True,specialize,separate) for c in clients}
    # The ordinary Adapton history needs a build without the fixed-width contract.
    oracle=clean['bound'] if 'bound' in clean else build(source,t,'bound',False)
    for n in (128,512):
        for c in ['adapton']+clients:
            path=t/(c+'.json')
            trial(clean.get(c,oracle),n,side,12345,
                  'adapton' if c=='adapton' else 'bound','trace',path)
            assert path.stat().st_size>100
            run('cmp',t/'adapton.json',path)
            print('MATCH',n,side,c,path.stat().st_size,flush=True)
        for seed in range(12345,12348):
            for c in clients:
                a=check(audit[c],n,side,seed)
                if c==clients[0]: baseline=a
                assert all(x[:4]+x[5:]==y[:4]+y[5:] for x,y in zip(a,baseline))
                save(n,side,seed,c,-1,a)
            for rep in range(12):
                if specialize is None:
                    j=(seed+rep)%3
                    order=clients[j:]+clients[:j]
                    if rep%2: order.reverse()
                else:
                    # Balanced Latin square, every ordered neighbor once per cycle.
                    order=[clients[(seed+rep+i)%4] for i in (0,1,3,2)]
                for c in order:
                    save(n,side,seed,c,rep,trial(clean[c],n,side,seed,'bound','time'))

if __name__=='__main__':
    assert sys.argv[1] in ('A','B')
    with tempfile.TemporaryDirectory() as tmp: main(Path(tmp),sys.argv[1])
