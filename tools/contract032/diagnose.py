"""Count definition comparisons in disposable builds. Never time these binaries."""
from pathlib import Path
import shutil, subprocess, sys, tempfile

modules = 'siphash symbol proj history engine counters random list level_tree list_tree hash_trie loop adapton mtime_clock sorts'.split()
def instrument(source):
    def edit(old,new):
        nonlocal source
        assert source.count(old)==1, old
        source=source.replace(old,new)
    edit('let alloc_same (a', '''let guards, distinct_args, comparing = ref 0, ref 0, ref false
let () = at_exit (fun () -> Printf.eprintf "%d %d\\n" !guards !distinct_args)
let alloc_same (a''')
    edit('Option.equal Symbol.equal a.space b.space && same_body a.body b.body',
         '''Option.equal Symbol.equal a.space b.space &&
       (if !comparing && a.body.f == b.body.f && a.body.arg != b.body.arg then incr distinct_args;
        same_body a.body b.body)''')
    edit('let edge_signaled', '''let measured a b =
  incr guards; comparing := true;
  let result = alloc_same a b in comparing := false; result
let edge_signaled''')
    return source.replace('alloc_same a edge.target.node','measured a edge.target.node')

for variant in ('stock','combined','installed'):
    with tempfile.TemporaryDirectory() as tmp:
        d=Path(tmp)/variant
        shutil.copytree(Path(sys.argv[1])/variant,d)
        p=d/'engine.ml'
        p.write_text(instrument(p.read_text()))
        def run(*args):
            subprocess.run(['ocamlopt','-I','+unix',*args],cwd=d,check=True)
        run('-c',*[m+'.ml' for m in modules[4:]])
        run('unix.cmxa',*[m+'.cmx' for m in modules],'demand.ml','-o','probe')
        for demand in ['10','100']:
            for seed in range(12345,12348):
                result=subprocess.run(['./probe',str(seed),demand,'adapton','check'],cwd=d,
                                      capture_output=True,text=True,check=True)
                counts=result.stderr.split()
                assert len(counts)==2
                print(variant,demand,seed,*map(int,counts),flush=True)
