"""Run after build.py. Test sharing apart from edge contraction."""
from pathlib import Path
import subprocess as sp, shutil, sys
root=Path(sys.argv[1]).resolve()
mods='siphash symbol proj history engine counters random list level_tree list_tree hash_trie loop adapton mtime_clock sorts'.split()
for variant in ['audit','share']:
    d=root/variant
    shutil.copytree(root/'stock',d,dirs_exist_ok=True)
    p=d/'sorts.ml'
    s=p.read_text()
    marker='   let live=Array.sub chunk start (Array.length chunk-start)in'
    assert s.count(marker)==1
    condition='start=0 && Array.for_all (fun (_,s)->match s.Symbol.kind with Symbol.Call _->false | _->true) chunk'
    if variant=='share':
        s=s.replace(marker,'   if '+condition+' then chunk else (\n'+marker).replace('| _->())live;live)','| _->())live;live))')
    else:
        s=s.replace('let out_leaf symbol chunk =','''let slots=ref 0 and reusable=ref 0 and patched=ref 0
let () = at_exit (fun () -> Printf.printf "COPY %d %d %d\\n" !slots !reusable !patched)
let out_leaf symbol chunk =''').replace(marker,'''   slots := !slots + Array.length chunk - start;
   if '''+condition+''' then reusable := !reusable + Array.length chunk;
'''+marker).replace('let a=Array.copy b.base in','T.patched := !(T.patched) + Array.length b.base; let a=Array.copy b.base in')
    p.write_text(s)
    sp.run(['ocamlopt','-c','sorts.ml'],cwd=d,check=True)
    sp.run(['ocamlopt','-I','+unix','unix.cmxa',*[m+'.cmx' for m in mods],'demand.ml','-o','demand'],cwd=d,check=True)
    if variant=='audit':
        for fraction in [10,100]:
            for seed in range(12345,12348):
                r=sp.check_output([d/'demand',str(seed),str(fraction),'adapton','time'],text=True)
                print(fraction,seed,r.split('COPY ')[1].strip(),flush=True)
