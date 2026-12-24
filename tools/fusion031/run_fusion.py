from pathlib import Path
import json,sys,tempfile,subprocess,shutil,os
sys.path.insert(0,str(Path(__file__).resolve().parents[1]/'arena031'))
from replay import blocks,change,copy_tree,dune,emit,exe,inline,layout,prepare,probes,run,save,trial
from fuse import fuse

def diagnostic(d,c):
    p=d/'src/engine.ml'
    change(p,'let get_at_slot (s:slot)','''let passed=ref 0 and failed=ref 0
let forwarded_get=ref 0 and forwarded_force=ref 0 and loads=ref 0 and entries=ref 0
let get_at_slot (s:slot)''')
    change(p,'    | N_cell v -> v\n    | N_thunk _ -> fail "get','    | N_cell v -> incr loads; v\n    | N_thunk _ -> fail "get')
    change(p,'let rec force_inner repairing proj (s : slot) (t : thunk_node) : value =',
             'let rec force_inner repairing proj (s : slot) (t : thunk_node) : value = incr entries;')
    if c!='fused':
        change(p,'      holds\n      && begin','      incr (if holds then passed else failed);\n      holds\n      && begin')
    if c=='fused':
        change(p,'      match verdict with','      incr (if verdict == Aligned_trace then passed else failed);\n      match verdict with')
        change(p,'        f.forward <- Retry;\n        v','''        incr forwarded_get;
        assert (match s.node with N_cell x -> x == v | _ -> false);
        f.forward <- Retry;
        v''')
        change(p,'      let t = thunk_of s in\n      !e.meta','''      let t = thunk_of s in
      incr forwarded_force;
      assert (not (any_signaled t.trace) && (match t.result with Some x -> x == v | _ -> false));
      !e.meta''')
    a=d/blocks/'replay.ml'
    change(a,'else Adapton.Timing','else Adapton.Performance')
    change(a,'in hits:=0;', 'in reset_stats();passed:=0;failed:=0;forwarded_get:=0;forwarded_force:=0;loads:=0;entries:=0;hits:=0;')
    change(a,'    zero();','''    let open Adapton in
    let z=stats () in
    assert (!passed + !failed = z.repair_checks);
    Printf.printf "EXTRA %d %d %d %d %d %d %d %d %d %d %d %d %d %d %d %d\\n"
      z.edge_signals z.edge_alignments z.readers_scanned z.repair_checks z.reevaluations
      z.aligned_repairs z.gets z.forces z.puts z.reuses !loads !entries !forwarded_get !forwarded_force !passed !failed;
    zero();''')

def build(source,t,c,audit):
    d=t/(c+('-check' if audit else '-time'))
    shutil.copytree(source,d,ignore=shutil.ignore_patterns('_build'))
    if audit: probes(d)
    if c in ('separate','fused'):
        layout(d);inline(d)
    if c=='fused': fuse(d/'src/engine.ml',change)
    if audit: diagnostic(d,c)
    return dune(d,exe)

def check(binary,n,side,k,client):
    out=subprocess.check_output([binary,str(k),str(n),side,client,'check'],text=True)
    def read(tag,w):
        a=[list(map(int,l.split()[1:])) for l in out.splitlines() if l.startswith(tag+' ')]
        assert len(a)==33 and all(len(v)==w for v in a)
        return a
    return [x+y for x,y in zip(read('WORK',5),read('EXTRA',16))]

def main(t,side):
    source=t/'source';source.mkdir();copy_tree(source);emit(source);prepare(source)
    clients={'adapton':'adapton','separate':'bound','fused':'bound','peer':'peer'}
    clean={c:build(source,t,c,False) for c in list(clients)[:3]}
    audit={c:build(source,t,c,True) for c in list(clients)[:3]}
    clean['peer']=clean['adapton'];audit['peer']=audit['adapton']
    for n in (128,512):
        for seed in (12345,12346,12347):
            metrics={}
            for c,client in clients.items():
                if c!='peer':
                    path=t/(c+'.json')
                    trial(clean[c],n,side,seed,client,'trace',path)
                    assert path.stat().st_size>100
                    run('cmp',t/'adapton.json',path)
                metrics[c]=check(audit[c],n,side,seed,client)
                save(n,side,seed,c,-1,metrics[c])
            for x,y in zip(metrics['separate'],metrics['fused']):
                assert x[:4]+x[5:15]+x[19:]==y[:4]+y[5:15]+y[19:]
                assert x[15]==y[15]+y[17] and x[16]==y[16]+y[18]
            print('MATCH',n,side,seed,flush=True)
            for rep in range(12):
                for i in (0,1,3,2):
                    c=list(clients)[(seed+rep+i)%4]
                    save(n,side,seed,c,rep,trial(clean[c],n,side,seed,clients[c],'time'))

if __name__=='__main__':
    assert sys.argv[1] in ('A','B')
    with tempfile.TemporaryDirectory() as tmp: main(Path(tmp),sys.argv[1])
