"""Instrument disposable copies only. Use the same inputs for timing and counts."""
import json
from pathlib import Path
import subprocess
import tempfile

root = Path.cwd()
def run(*args, **kw):
    subprocess.run(args, check=True, **kw)

def copy_tree(tmp):
    with tempfile.TemporaryFile() as archive:
        run('git', 'archive', 'HEAD', stdout=archive)
        archive.seek(0)
        run('tar', '-x', '-C', tmp, stdin=archive)

def change(file, old, new, count=1):
    s = file.read_text()
    assert s.count(old) == count, (file, old, s.count(old))
    file.write_text(s.replace(old,new))
import sys
import time
here=Path(__file__).resolve().parent
blocks=Path('tools/report030/blocks')
exe=blocks/'matrix.exe'
clients=['adapton','plan','bound','peer','fresh']

def dune(t,target):
    run('opam','exec','--','dune','build','--root',str(t),'--profile','report030',str(target))
    return t/'_build/default'/target

def prepare(t):
    engine=t/'src/engine.ml'
    change(engine,'let put_node ?(poke = false) id node =',
           'let put_node_at ?(poke = false) (s:slot) id node =')
    change(engine,'  let s = slot_of id in\n  let existed, same =','  let existed, same =')
    change(engine,'(* ---- handles *)','''let put_node ?(poke=false) id node =
  put_node_at ~poke (slot_of id) id node

(* ---- handles *)''')
    change(engine,"let get_at (c : 'a cell)", "let get_at_slot (s:slot) (c : 'a cell)")
    change(engine,'  let s = slot_find c.cell_name in\n','')
    change(engine,'(** [get c]:','let get_at c p = get_at_slot (slot_find c.cell_name) c p\n\n(** [get c]:')
    with engine.open('a') as f: f.write('\n'+(here/'bind.ml').read_text())

    matrix=t/blocks/'matrix.ml'
    change(matrix,'let cuts=if not inc','''let staged=client="plan" || client="bound" || client="fixed"
let cuts=if staged || not inc''')
    change(matrix,'let starts=if not inc','''let starts=if staged then Array.of_list(List.map (fun (i,_,_)->i) (fst (Plan.select n)))
 else if not inc''')
    change(matrix,'let () =\n let write,ask=match client with',(here/'staged.ml').read_text()+'''
let () =
 let before=Mtime_clock.elapsed_ns() in
 let write,ask=match client with
 | "plan" -> staged_product false | "bound" | "fixed" -> staged_product true''')
    change(matrix,' let edit i remove=', ''' let ready=Mtime_clock.elapsed_ns() in
 let edit i remove=''')
    change(matrix,' run clock 32 edit ask (fun _->verify)',''' run clock 32 edit ask (fun _->verify);
 Printf.printf "PHASE %Ld %Ld\\n" (Int64.sub before clock) (Int64.sub ready before);
 if Sys.argv.(5)="trace" then (
   let ch=open_out_bin Sys.argv.(6) in
   output_string ch (History.to_json (history())); close_out ch)''')
    change(t/blocks/'replay.ml','Adapton.set_mode Adapton.Timing',
           'Adapton.set_mode (if Sys.argv.(5)="trace" then Adapton.History else Adapton.Timing)')

def probes(t):
    engine=t/'src/engine.ml'
    change(engine,'let bind_fixed name','let hits = ref 0 and full = ref 0\nlet bind_fixed name')
    change(engine,'(* Matched puts','incr hits; (* Matched puts')
    change(engine,'| _ -> put_node_at s id (fresh ())','| _ -> incr full; put_node_at s id (fresh ())')
    change(engine,'let slot_find id = ST.find','''let lookups=ref 0 and reclaimed=ref 0 and created=ref 0
let slot_find id = incr lookups; ST.find''')
    change(engine,'        f.opos <- i + 1;', '        incr reclaimed; f.opos <- i + 1;')
    change(engine,'and fresh_edge ?meta_begin (target : slot) target_meta action =',
           'and fresh_edge ?meta_begin (target : slot) target_meta action = incr created;')
    change(t/'src/symbol.ml','let make kind =','let made=ref 0\nlet make kind = incr made;')
    replay=t/blocks/'replay.ml'
    change(replay,'let start () = Gc.full_major (); Mtime_clock.elapsed_ns ()','''let zero () =
  let open Adapton in hits:=0;full:=0;lookups:=0;reclaimed:=0;created:=0;Symbol.made:=0
let opening=ref 0.
let cost=let a=Gc.allocated_bytes() in Gc.allocated_bytes() -. a
let start () = Gc.full_major (); zero(); opening:=Gc.allocated_bytes(); Mtime_clock.elapsed_ns ()''')
    change(replay,'    if step>0 then edit','''    let entry=if step=0 then !opening else Gc.allocated_bytes() in
    if step>0 then edit''')
    change(replay,'    times.(step) <-','''    let bytes=Gc.allocated_bytes() -. entry -. cost in
    if client="fixed" then Printf.printf "PUT %d %d\\n" !(Adapton.hits) !(Adapton.full);
    Printf.printf "WORK %d %d %d %d %.0f\\n" !(Adapton.lookups) !(Adapton.reclaimed)
       !(Adapton.created) !(Adapton.Symbol.made) bytes;
    zero();
    times.(step) <-''')

def emit(t):
    gen=t/'tools/report031'
    (gen/'dune').write_text('(executable (name emit) (modules emit) (libraries adapton))\n')
    binary=dune(t,'tools/report031/emit.exe')
    start=time.monotonic()
    source=t/blocks/'plan.ml'
    with source.open('wb') as out: run(binary,stdout=out)
    print("BUILD",source.stat().st_size,time.monotonic()-start,flush=True)

def trial(binary,n,side,seed,client,mode,*args):
    lines=subprocess.check_output([binary,str(seed),str(n),side,client,mode,*args],text=True).splitlines()
    if mode=='time':
        ts=list(map(int,lines[-2].split()))
        phases=list(map(int,lines[-1].split()[1:]))
        assert len(ts)==33 and ts==sorted(ts) and len(phases)==2 and sum(phases)<=ts[0]
        return phases+ts
    if mode=='check':
        rows=[list(map(int,x.split()[1:])) for x in lines if x.startswith('WORK ')]
        assert len(rows)==33 and all(len(x)==5 for x in rows)
        if client=='fixed':
            puts=[list(map(int,x.split()[1:])) for x in lines if x.startswith('PUT ')]
            assert len(puts)==33 and puts[0][0]==0 and puts[0][1]>0
            assert all(h>0 and f==0 for h,f in puts[1:])
            return [r+p for r,p in zip(rows,puts)]
        return rows

def save(n,side,seed,c,rep,v):
    print("LINK",json.dumps([n,side,seed,c,rep,v],separators=(',',':')),flush=True)

def main(t,side):
    copy_tree(t)
    emit(t)
    prepare(t)
    clean=t/'clean'
    clean.write_bytes(dune(t,exe).read_bytes())
    clean.chmod(0o755)
    probes(t)
    audit=dune(t,exe)
    for n in (128,512):
        for c in [*clients[:3],"fixed"]:
            path=t/(c+'.json')
            trial(clean,n,side,12345,c,'trace',path)
            assert path.stat().st_size>100
            run('cmp',t/'adapton.json',path)
            print('MATCH',n,side,c,path.stat().st_size,flush=True)
        for seed in range(12345,12348):
            metrics={}
            for c in [*clients,"fixed"]:
                a=trial(audit,n,side,seed,c,'check')
                metrics[c]=a
                save(n,side,seed,c,-1,a)
            for c in clients[1:3]:
                assert [r[1:3] for r in metrics[c]]==[r[1:3] for r in metrics['adapton']]
            assert [r[:4] for r in metrics['bound']]==[r[:4] for r in metrics['fixed']]
            for rep in range(10):
                pair=['bound','fixed']
                if (rep+seed)%2: pair.reverse()
                for c in pair:
                    save(n,side,seed,c,rep+10,trial(clean,n,side,seed,c,'time'))
            for rep in range(len(clients)):
                j=(seed+rep)%len(clients)
                for c in clients[j:]+clients[:j]:
                    save(n,side,seed,c,rep,trial(clean,n,side,seed,c,'time'))

if __name__=='__main__':
    assert sys.argv[1] in ('A','B')
    with tempfile.TemporaryDirectory() as tmp: main(Path(tmp),sys.argv[1])
