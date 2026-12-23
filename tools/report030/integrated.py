"""Run inside a git checkout with the pre-input revision available."""
from pathlib import Path
import json, subprocess as sp, sys, tempfile, tarfile, io
base='f8738a0306626b24d94f04984190b0c5ca8c0604'
root=Path(__file__).resolve().parents[2]
# Memory probes run in a separate build. Keep the editor and answer alive
# during the final full collection. Report total live heap, including input.
probe="""
let profile_start = ref 0.
let profile_alloc = Array.make 129 0.
let profile_count = ref 0
let profile_begin () = profile_start := Gc.allocated_bytes ()
let profile_sample last keep =
  let i = !profile_count in
  profile_alloc.(i) <- Gc.allocated_bytes () -. !profile_start;
  incr profile_count;
  if last then (
    let live = (Gc.stat ()).live_words * (Sys.word_size / 8) in
    ignore (Sys.opaque_identity keep);
    Printf.eprintf "HEAP %d" live;
    for j=0 to i do Printf.eprintf " %.0f" profile_alloc.(j) done;
    Printf.eprintf "\\n%!")
"""
def instrument(p):
    s=p.read_text()
    def sub(a,b):
        nonlocal s
        assert s.count(a)==1,(p,a)
        s=s.replace(a,b)
    if p.stem=='replay':
        sub('Gc.full_major ();','Gc.full_major (); profile_begin ();')
        sub('if check then verify','profile_sample (step=steps) (edit,ask,root); if check then verify')
    elif p.stem=='demand':
        sub('let start=Mtime','let ()=profile_begin ()\nlet start=Mtime')
        sub('if checking then (','profile_sample (i=128) (edit,ask,answer); if checking then (')
    elif p.stem=='hull':
        sub('let t=now() in\n   let update','profile_begin (); let t=now() in\n   let update')
        sub('total:=Int64.add','profile_sample (!profile_count=32) (update,ask,output,read); total:=Int64.add')
    else:
        marker='let start=Sys.time()in' if p.stem=='reversal' else 'let t=Sys.time() in'
        sub(marker,'profile_begin (); '+marker)
        e='e' if p.stem=='reversal' else 'i'
        sub('ask();times.',f'ask();profile_sample ({e}=128) (edit,ask,inspect);times.')
    p.write_text(probe+s)
def jobs(group):
    if group.startswith('sort'):
        yield group,'demand/demand','S '+group[4:]+' C M','adapton',['incremental','structural']
    if group=='scope':
        for w,exe in [(1,'single'),(8,'scope')]:
            for c in ['general','bespoke']:
                yield c+str(w),'polished/'+exe,f'M 50000 9 S C {w}',c,['peer']
        yield 'reverse','polished/reversal','M 50000 S 0 C','adapton',['peer']
    if group=='geometry':
        for d in ['disk','gaussian']:
            yield d,'quickhull/hull',f'S 50000 {d} 7 C M pivot ordinary pivot','isolate',['ordinary']
        for d in ['uniform','clustered']:
            yield d,'blocks/quad',f'S 100000 {d} C M','adapton',['peer']
    if group=='matrix':
        for d in ['A','B']:
            yield 'matrix'+d,'blocks/matrix',f'S 512 {d} C M','adapton',['peer']
def run(group,folder):
    cases=list(jobs(group))
    assert cases
    builds={}
    for rev,ref in [('before',base),('current','HEAD')]:
        path=folder/rev
        archive=sp.check_output(['git','archive',ref],cwd=root)
        with tarfile.open(fileobj=io.BytesIO(archive)) as t:t.extractall(path,filter='data')
        builds[rev]=path
    for memory in [False,True]:
        for path in builds.values():
            targets=sorted({'tools/report030/'+c[1]+'.exe' for c in cases})
            if memory:
                for f in {t.replace('matrix.exe','replay.exe').replace('quad.exe','replay.exe') for t in targets}:
                    instrument((path/f).with_suffix('.ml'))
            sp.run(['opam','exec','--','dune','build','--profile','report030',*targets],cwd=path,check=True)
        for tag,exe,cmd,client,peers in cases:
            methods=['before','current','fresh']+peers
            seeds=range(12345,12352) if tag.startswith('sort') else ([17,42,73] if client in ['general','bespoke'] else range(12345,12348))
            length=33 if exe.startswith(('quickhull','blocks/matrix')) else 129
            for seed in seeds:
                for rep in ([-1] if memory else range(-2,len(methods))):
                    if not memory and rep==-1:continue
                    off=(seed+rep)%len(methods)
                    for c in methods[off:]+methods[:off]:
                        mode='check' if rep==-2 else 'time'
                        args=cmd.replace('S',str(seed)).replace('C',client if c in ['before','current'] else c).replace('M',mode).split()
                        binary=builds['before' if c=='before' else 'current']/('_build/default/tools/report030/'+exe+'.exe')
                        r=sp.run([binary,*args],text=True,capture_output=True)
                        if r.returncode:raise RuntimeError((binary,args,r.stderr[-600:]))
                        if rep==-2:
                            if exe.endswith('hull'):
                                checked,_,stale=map(int,r.stdout.split())
                                assert checked==33 and stale==0
                            continue
                        if memory:
                            line,=[l for l in r.stderr.splitlines() if l.startswith('HEAP ')]
                            live,*xs=map(int,line.split()[1:])
                        else:
                            live=None
                            xs=list(map(int,r.stdout.split(',')[7:] if tag=='reverse' else r.stdout.split()))
                            if exe.startswith('polished'):xs=[1000*x for x in xs]
                        assert len(xs)==length and xs==sorted(xs) and xs[0]>0
                        print('PAIR '+json.dumps([tag,seed,rep,c,live,xs],separators=(',',':')),flush=True)
if __name__=='__main__':
    with tempfile.TemporaryDirectory() as d:run(sys.argv[1],Path(d))
