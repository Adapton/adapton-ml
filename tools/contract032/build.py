"""Build disposable native clients, excluding only the peer adapters."""
from pathlib import Path
import subprocess as sp
import shutil, sys

root = Path(__file__).resolve().parents[2]
out = Path(sys.argv[1]).resolve()
source = root/'tools/report030'
def cut(s,a,b):
    return s[:s.index(a)] + s[s.index(b,s.index(a)):]
def read(f):
    return (source/(f+'.ml')).read_text()
clients = {}
clients['single']=cut(read('polished/single'),'module I =','let ()=\n assert').replace('if Sys.argv.(5)="peer" then peer() else ','')
clients['scope']=cut(read('polished/scope'),'module I =','let ()=\n assert').replace('| "peer"->peer()','')
clients['reversal']=cut(read('polished/reversal'),'module I =','let trial').replace('if Sys.argv.(5)="peer" then peer else ','')
clients['demand']=read('demand/demand').replace('module I=Incremental.Make ()','').split(' else (\n  let top=max_int')[0]+' else assert false\nlet ()=if Sys.argv.(3)="fresh" then fresh() else run false\n'
h=read('quickhull/hull').replace('module I = Incremental.Make ()','')
h=cut(h,'let incremental ()','(* Driver layer')
clients['hull']=cut(h,'let run_incremental','let run_adapton').replace('trial run_incremental','assert false')
clients['quad']=cut(read('blocks/quad'),'(* One private memo','let () =').replace('trial (peer src) unpack','assert false')
clients['matrix']=cut(read('blocks/matrix'),'let peer ()','let adapton ()').replace('| "peer"->peer ()','')
stamp = '''
let () =
  if Sys.getenv_opt "SPACE032" = Some "1" then (
    let allocated = Gc.allocated_bytes () in
    let live = (Gc.stat ()).live_words in
    let nodes,edges = Engine.graph_size () in
    Printf.printf "SPACE %.0f %d %d %d\\n" allocated live nodes edges)
'''
for variant in ['stock','combined','installed']:
    d=out/variant
    d.mkdir(parents=True,exist_ok=True)
    def run(*args):
        sp.run(args,cwd=d,check=True)
    for p in (root/'src').glob('*.ml'):
        shutil.copy(p,d)
    # Recover the two original controls in the disposable build.
    run('patch','-R','-s','-i',str(root/'tools/contract032/installed.patch'))
    if variant=='installed':
        run('patch','-s','-i',str(root/'tools/contract032/installed.patch'))
    if variant=='combined':
        run('patch','-s','-i',str(root/'tools/contract032/engine.patch'))
    (d/'mtime_clock.ml').write_text('let elapsed_ns () = Int64.of_float (Sys.time () *. 1e9)\n')
    sorts=read('demand/sorts')
    if variant!='installed':
        sorts=cut(sorts,'   (* Published chunks','   let live=Array.sub chunk').replace('| _->())live;live))','| _->())live;live)')
    (d/'sorts.ml').write_text(sorts)
    (d/'replay.ml').write_text(read('blocks/replay').split('let observe')[0].split('\n',1)[1])
    shutil.copy(source/'quickhull/orientation.c',d)
    mods='siphash symbol proj history engine counters random list level_tree list_tree hash_trie loop adapton mtime_clock'.split()
    run('ocamlopt','-I','+unix','-c',*[m+'.ml' for m in mods],'orientation.c','sorts.ml','replay.ml')
    for c,s in clients.items():
        (d/(c+'.ml')).write_text(s+stamp)
        extra={'hull':['orientation.o'],'demand':['sorts.cmx'],'quad':['replay.cmx'],'matrix':['replay.cmx']}.get(c,[])
        run('ocamlopt','-I','+unix','unix.cmxa',*[m+'.cmx' for m in mods],*extra,c+'.ml','-o',c)
    shutil.copy(root/'tools/contract032/check.ml',d)
    run('ocamlopt','-I','+unix','unix.cmxa',*[m+'.cmx' for m in mods],'check.ml','-o','check')
    run('./check')
