"""Scope-only ablations on temporary checkouts. Never install these builds."""
import sys, filecmp
from pathlib import Path
sys.path.insert(0,str(Path(__file__).resolve().parents[1]/'fusion031'))
from scope_checks import folder,prepare,copy_tree,dune,change,subprocess,os,tempfile,json

variants=['stock','unit','child','both']
clients=['general','bespoke']
seeds=[17,42,73]

def patch(t,v,audit,name):
    p=t/'src/engine.ml'
    a=t/folder/(name+'.ml')
    if audit:
        prepare(t)
        change(p,'let outcomes =','let skips = Array.make 3 0\nlet outcomes =')
        change(a,'reset_stats();','Array.fill skips 0 3 0; reset_stats();')
        change(a,'  let z=stats() in','''  Printf.printf "SKIP %d %d %d %d\\n" skips.(0) skips.(1) skips.(2) (stats()).edge_signals;
  let z=stats() in''')
    else:
        change(t/folder/'dune','adapton incremental','adapton incremental mtime.clock.os')
        change(a,'set_mode(Timing)' if name=='scope' else 'set_mode(if movie then History else Timing)',
               'set_mode(if Array.length Sys.argv > 7 then History else Timing)')
        change(a,'let t=Sys.time() in','let t=Mtime_clock.elapsed_ns() in')
        change(a,'1e6*.(Sys.time()-.t)','Int64.to_float (Int64.sub (Mtime_clock.elapsed_ns()) t)')
        with a.open('a') as f:
            f.write('''
let () = if Array.length Sys.argv > 7 then (
  let ch=open_out_bin Sys.argv.(7) in
  output_string ch (History.to_json(history()));close_out ch)
''')
    if v=='unit':
        change(p,'(match p with [] -> same_value v seen | _ -> ( match Proj.apply p v with Some x -> same_value x seen | None -> false))\n                && not (thunk_dirty edge.target)',
               ('(assert (p=[] && v==Obj.repr () && seen==Obj.repr ()); skips.(0)<-skips.(0)+1; true)' if audit else
                '(ignore v; ignore p; ignore seen; true)')+' && not (thunk_dirty edge.target)')
    if v in ['child','both']:
        change(p,'let set_signaled (x','let marks = ref 0\nlet set_signaled (x')
        change(p,'    x.signaled <- b;', '    if b then incr marks;\n    x.signaled <- b;')
        change(p,'let v = force_inner edge [] edge.target tt in','let prior = !marks in\n                let v = force_inner edge [] edge.target tt in')
        def test(i,dirty):
            proof=f'(assert (not ({dirty})); skips.({i})<-skips.({i})+1; true)' if audit else 'true'
            return f'(if prior = !marks then {proof} else not ({dirty}))'
        change(p,'&& not (thunk_dirty edge.target)','&& '+test(1,'thunk_dirty edge.target'))
        if v=='both':
            change(p,'and repair_trace trace i =','and repair_trace trace prior i =')
            change(p,'repair_trace trace (i + 1)','repair_trace trace prior (i + 1)',2)
            change(p,'repair_trace trace 0','repair_trace trace !marks 0',2)
            change(p,'(not (any_signaled trace) || repair_trace', '('+test(2,'any_signaled trace')+' || repair_trace')

def main(tmp,case):
    width,name=(1,'single') if case=='one' else (8,'scope')
    env=dict(os.environ,SCOPE_EDITS='reach' if case=='reach' else 'original')
    binaries={}
    def run(v,c,k,mode='time',*extra):
        return subprocess.check_output([binaries[v,mode=='check'],mode,'100000','9',str(k),c,str(width),*extra],env=env,text=True)
    def emit(tag,*r):
        print(tag,json.dumps([case,*r],separators=(',',':')),flush=True)
    for v in variants:
        for audit in [False,True]:
            t=tmp/(v+str(audit))
            t.mkdir()
            copy_tree(t)
            patch(t,v,audit,name)
            binaries[v,audit]=dune(t,folder/(name+'.exe'))
    for k in seeds:
        for c in ['fresh','peer',*clients]:
            for v in variants if c in clients else ['stock']:
                out=run(v,c,k,'check')
                if c not in clients: continue
                def rows(prefix):
                    return [list(map(int,x.split()[1:])) for x in out.splitlines() if x.startswith(prefix+' ')]
                steps,skips=rows('STEP'),rows('SKIP')[1:]
                assert len(steps)==len(skips)==128
                events=tmp/v
                run(v,c,k,'time',events)
                if v=='stock': baseline=steps, [x[-1] for x in skips]
                assert baseline==(steps,[x[-1] for x in skips])
                assert events.stat().st_size>100 and filecmp.cmp(tmp/'stock',events,shallow=False)
                emit('CHECK',k,c,v,list(map(sum,zip(*(x[4:] for x in steps)))),list(map(sum,zip(*skips))))
    lines=[(v,c) for v in variants for c in clients]+[('stock','fresh'),('stock','peer')]
    for k in seeds:
        for r in range(10):
            for i in [0,1,9,2,8,3,7,4,6,5]:
                v,c=lines[(r+i+k)%10]
                ts=list(map(int,run(v,c,k).split()))
                assert len(ts)==129 and ts==sorted(ts)
                emit('ALIGN',k,r,c,v,ts)

if __name__=='__main__':
    with tempfile.TemporaryDirectory() as tmp: main(Path(tmp),sys.argv[1])
