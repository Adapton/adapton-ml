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

here=Path(__file__).resolve().parent
clients=['original','labels','derived','prepared','incremental']
seeds=range(12345,12352)

def build(t):
    run('opam','exec','--','dune','build','--root',str(t),'--profile','report030',
        'tools/report030/demand/demand.exe')
    return t/'_build/default/tools/report030/demand/demand.exe'

def modify(t,client,check):
    sym=t/'src/symbol.ml'
    d=t/'tools/report030/demand/demand.ml'
    if client!='original':
        module=(here/'cache.ml').read_text()
        labels=client=='labels'
        module=module.replace('SIZE','32' if labels else '2048')
        module=module.replace('CASES','Text _' if labels else 'Text _ | Call _ | Tag _')
        change(sym,'let make kind =','let construct kind =')
        change(sym,'let nat n =',module+'\nlet nat n =')
        change(d,"let run peer =","let run peer = Symbol.active := true;")
    if client=='prepared':
        change(d,'let leaves=Array.make m None in','''let filter=Symbol.text "filtered" in
  for j=0 to m-1 do
   let s=sym(at j)in
   ignore(LT.leaf_name s);
   ignore(Symbol.call filter (Symbol.call (Symbol.text "chunkSort") s));
   if j>0 then (
     ignore(LT.binary_name s);
     ignore(Symbol.call filter (Symbol.call (Symbol.text "cmerge") s)))
  done;
  let leaves=Array.make m None in''')
    if not check: return
    change(sym,'  pos := 0;', '''  let j=match kind with Nat _->0 | Text _->1 | Call _->2 | Tag _->3 in
  made.(j)<-made.(j)+1;
  pos := 0;''')
    change(sym,'let pos = ref 0','let pos = ref 0\nlet made = Array.make 5 0')
    change(sym,'let h64 = Siphash.hash_sub','made.(4)<-made.(4)+ !pos; let h64 = Siphash.hash_sub')
    change(d,'let ()=set_mode Timing','''let trace=Sys.argv.(4)="trace"
let ()=set_mode (if trace then History else Timing)
let ()=Array.fill Symbol.made 0 5 0
let now=Gc.allocated_bytes()
let overhead=Gc.allocated_bytes() -. now
let opening=Gc.allocated_bytes()''')
    change(d,'  if i>0 then (let p,x=edits.(i-1) in edit p x);','''  let before=if i=0 then opening else Gc.allocated_bytes() in
  if i>0 then (let p,x=edits.(i-1) in edit p x);''')
    change(d,'  ts.(i)<-', '''  let bytes=Gc.allocated_bytes() -. before -. overhead in
  let a=Symbol.made in
  Printf.printf "MAKE %d %d %d %d %d %.0f\\n" a.(0) a.(1) a.(2) a.(3) a.(4) bytes;
  Array.fill a 0 5 0;
  ts.(i)<-''')
    change(d,'Array.iter (Printf.printf "%Ld ") ts;', '''if trace then (
    let h=history() in
    let ch=open_out_bin Sys.argv.(5) in
    output_string ch (History.to_json h);close_out ch);
 Array.iter (Printf.printf "%Ld ") ts;''')

def main(tmp):
    clean={}; counted={}
    for c in clients[:-1]:
        t=tmp/c
        t.mkdir()
        copy_tree(t)
        for diag in (False,True):
            if diag:
                for f in ['src/symbol.ml','tools/report030/demand/demand.ml']:
                    (t/f).write_bytes((root/f).read_bytes())
            modify(t,c,diag)
            dest=t/('audit' if diag else 'plain')
            dest.write_bytes(build(t).read_bytes())
            dest.chmod(0o755)
            (counted if diag else clean)[c]=dest
    clean['incremental']=clean['original']
    counted['incremental']=counted['original']
    for seed in seeds:
        for c in clients:
            name='structural' if c=='incremental' else 'adapton'
            args=[str(seed),'10',name]
            rows=subprocess.check_output([counted[c],*args,'check'],text=True)
            data=[list(map(int,r.split()[1:])) for r in rows.splitlines() if r.startswith('MAKE ')]
            assert len(data)==129 and all(len(r)==6 for r in data)
            print('SYMBOL',json.dumps([c,seed,-1,data],separators=(',',':')),flush=True)
            if c!='incremental' and seed==12345:
                path=tmp/(c+'.json')
                run(counted[c],*args,'trace',str(path),stdout=subprocess.DEVNULL)
                assert path.stat().st_size>100
                run('cmp',tmp/'original.json',path)
                print('MATCH',c,path.stat().st_size,flush=True)
        for rep in range(len(clients)):
            start=(seed+rep)%len(clients)
            for c in clients[start:]+clients[:start]:
                name='structural' if c=='incremental' else 'adapton'
                data=list(map(int,subprocess.check_output([clean[c],str(seed),'10',name,'time']).split()))
                assert len(data)==129 and sorted(data)==data
                print('SYMBOL',json.dumps([c,seed,rep,data],separators=(',',':')),flush=True)

if __name__=='__main__':
    with tempfile.TemporaryDirectory() as tmp:
        main(Path(tmp))
