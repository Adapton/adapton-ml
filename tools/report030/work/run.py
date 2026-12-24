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

def trials(exes, mode):
    clients = list(exes)
    for seed in range(12345,12352):
        for rep in range(len(clients) if mode == 'time' else 1):
            start = (seed + rep) % len(clients)
            for client in clients[start:]+clients[:start]:
                exe, arg = exes[client]
                output = subprocess.check_output([exe,str(seed),'10',arg,mode],text=True)
                if mode == 'check':
                    values = [list(map(int,line.split()[1:])) for line in output.splitlines() if line.startswith('EDIT ')]
                    assert len(values)==128 and all(len(v)==9 for v in values)
                else:
                    values = list(map(int,output.strip().strip('[]').replace(',',' ').split()))
                    assert len(values)==129 and sorted(values)==values
                print('REPLAY',json.dumps([mode,seed,rep,client,values],separators=(',',':')),flush=True)

def pack(d):
    # Leave the Adapton client and driver unchanged. Specialize the peer to K9, 10%.
    change(d,'if fraction=0 then First.filter_leaf(b,bound)','if fraction<>10 then failwith "10% only"')
    change(d,'Dynarray.add_last kept(x,s)','Dynarray.add_last kept(x*n+Filter.slot s)')
    change(d,'Array.stable_sort(fun(x,_) (y,_)->Int.compare x y)items','Array.stable_sort Int.compare items')
    change(d,'(First.join () ())','''(fun a b ->
     let m=Array.length a and n=Array.length b in
     if m=0 then b else if n=0 then a else (
      let i=ref 0 and j=ref 0 in
      Array.init (m+n)(fun _->
       if !j=n || (!i<m && a.(!i)<=b.(!j)) then (incr i;a.(!i-1))
       else (incr j;b.(!j-1)))))''')
    change(d,'let key i=let x,s=a.(i)in x*n+Filter.slot s in','let key i=a.(i) in')
    change(d,'trial edit ask (Array.map(fun(x,s)->x*n+Filter.slot s))','trial edit ask Fun.id')

def probe(t,d):
    engine=t/'src/engine.ml'
    change(engine,'let same_value (a : value) (b : value) =', '''let merges = ref 0
let items = ref 0
let copies = ref 0
let leaves = ref 0
let comparisons = ref 0
let hits = ref 0
let checks = ref 0
let same_value (a : value) (b : value) = incr checks;''')
    lt=t/'src/level_tree.ml'
    change(lt,'let bound = k * Symbol.level_unit in\n  (* a chunk goes out','incr Engine.merges; let bound = k * Symbol.level_unit in\n  (* a chunk goes out')
    change(lt,'let chunk = array_of_rev len acc in','Engine.items := !Engine.items + len; let chunk = array_of_rev len acc in')
    sorts=d.with_name('sorts.ml')
    change(sorts,'let live=Array.sub chunk start','copies := !copies + Array.length chunk-start; let live=Array.sub chunk start')
    change(sorts,'let materialize (head,b,nil,stop) =','let materialize (head,b,nil,stop) =\n leaves := !leaves + Array.length b.base;')
    change(d,'if Sys.argv.(3)="structural" then\n    I.set_cutoff node (I.Cutoff.of_compare Stdlib.compare);','''I.set_cutoff node (I.Cutoff.of_compare (fun a b ->
     incr comparisons;
     let c=if Sys.argv.(3)="structural" then Stdlib.compare a b else if a==b then 0 else 1 in
     if c=0 then incr hits; c));''')
    change(d,'let a=Array.copy b.base in','leaves := !leaves + Array.length b.base; let a=Array.copy b.base in')
    change(d,'(right bound) ~f:', '''(right bound) ~f:(fun a b ->
      incr merges;
      if Array.length a>0 && Array.length b>0 then
       items := !items + Array.length a + Array.length b;
      ''')
    change(d,') in\n  let build=input source fork',' a b)) in\n  let build=input source fork')
    change(d,'Some(Array.sub a 0 !len)','copies := !copies + !len; Some(Array.sub a 0 !len)')
    change(d,'for i=0 to 128 do','''let empty=Gc.allocated_bytes() in
 let overhead=Gc.allocated_bytes() -. empty in
 for i=0 to 128 do
  merges:=0; items:=0; comparisons:=0; hits:=0; checks:=0; leaves:=0; copies:=0;
  let before=Gc.allocated_bytes() in''')
    change(d,'ts.(i)<-', '''let bytes=Gc.allocated_bytes() -. before -. overhead in
  if i>0 then Printf.printf "EDIT %d %d %d %d %d %d %d %d %.0f\\n"
    (fst edits.(i-1)) !merges !items !copies !leaves !comparisons !hits !checks bytes;
  ts.(i)<-''')

def build(t):
    run('opam','exec','--','dune','build','--root',str(t),'--profile','report030','tools/report030/demand/demand.exe',cwd=root)
    return t/'_build/default/tools/report030/demand/demand.exe'

with tempfile.TemporaryDirectory() as tmp:
    dirs=[Path(tmp)/tag for tag in ['original','packed']]
    for i,t in enumerate(dirs):
        t.mkdir()
        copy_tree(t)
        if i: pack(t/'tools/report030/demand/demand.ml')
    def compile_all():
        a,b=map(build,dirs)
        return {'adapton':(a,'adapton'),'structural':(a,'structural'),
                'physical':(a,'incremental'),'packed':(b,'structural')}
    clean=compile_all()
    for client,(exe,arg) in clean.items():
        (exe.parents[5]/'clean').write_bytes(exe.read_bytes())
        (exe.parents[5]/'clean').chmod(0o755)
    for t in dirs: probe(t,t/'tools/report030/demand/demand.ml')
    trials(compile_all(),'check')
    trials({c:(exe.parents[5]/'clean',arg) for c,(exe,arg) in clean.items()},'time')
