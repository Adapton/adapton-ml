"""Untimed checks on the actual Report 030 scope clients."""
from run_fusion import Path,copy_tree,dune,change,subprocess,os,tempfile,json

folder=Path('tools/report030/polished')
def prepare(t):
    engine=t/'src/engine.ml'
    change(engine,'let rec force_inner repairing','''let outcomes = Array.make 6 0
let record_check action holds =
  let i = (match action with Get _ -> 0 | Forced _ -> 2 | Put _ -> 4 | Forcing _ -> assert false)
          + (if holds then 0 else 1) in
  outcomes.(i) <- outcomes.(i)+1

let rec force_inner repairing''')
    change(engine,'      holds\n      && begin','      record_check edge.action holds;\n      holds\n      && begin')
    for name in ('scope','single'):
        p=t/folder/(name+'.ml')
        change(p,'set_mode(Timing)' if name=='scope' else 'set_mode(if movie then History else Timing)','set_mode Performance')
        change(p,' Array.iteri(fun i _->\n  let line=edits.', ''' let previous = ref [||] in
 Array.iteri(fun i _->
  reset_stats(); Array.fill outcomes 0 6 0;
  let line=edits.''')
        change(p,'  ask();times.(i)<-1e6*.(Sys.time()-.t);','''  ask();times.(i)<-1e6*.(Sys.time()-.t);
  let z=stats() in
  let answer=Array.concat(Array.to_list(inspect())) in
  if i>0 then begin
    let changed=ref 0 and flipped=ref 0 in
    Array.iteri(fun j v ->
      let old= !previous.(j) in
      if old<>v then incr changed;
      if (old<0)<>(v<0) then incr flipped)answer;
    assert(Array.fold_left (+) 0 outcomes=z.repair_checks);
    Printf.printf "STEP %d %d %d %d %d %d %d %d" i line !changed !flipped
      z.repair_checks z.edge_alignments z.aligned_repairs z.reevaluations;
    Array.iter (Printf.printf " %d") outcomes;
    print_newline()
  end;
  previous:=answer;'''.replace('!previous.(j)','(!previous).(j)'))

def main(t):
    copy_tree(t)
    prepare(t)
    for width,name in [(1,'single'),(8,'scope')]:
        binary=dune(t,folder/(name+'.exe'))
        for driver in (['original'] if width==1 else ['original','reach']):
            for seed in [17,42,73]:
                for client in ['general','bespoke']:
                    out=subprocess.check_output([binary,'check','100000','9',str(seed),client,str(width)],
                                                env=dict(os.environ,SCOPE_EDITS=driver),text=True)
                    steps=[list(map(int,x.split()[1:])) for x in out.splitlines() if x.startswith('STEP ')]
                    assert len(steps)==128 and all(len(x)==14 for x in steps)
                    print('SCOPE',json.dumps([width,driver,seed,client,steps],separators=(',',':')),flush=True)

if __name__=='__main__':
    with tempfile.TemporaryDirectory() as tmp: main(Path(tmp))
