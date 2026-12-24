"""Specialize disposable copies of the fixed product. Never change the installed library."""
from pathlib import Path
import sys
import tempfile
import shutil
sys.path.insert(0,str(Path(__file__).resolve().parents[1]/'report031'))
from run import blocks,change,copy_tree,dune,emit,exe,prepare,probes,run,save,trial

def layout(t):
    # Plan.Tile has two reads. Plan.Pair has two put/force pairs. The trace
    # cursor follows actual OCaml evaluation order, including sibling order.
    m=t/blocks/'matrix.ml'
    change(m,'(fun (i,_p,j,_q) ->','(fun (i,_p,j,_q) -> reserve_trace 2;')
    change(m,'(fun _ -> Branch(left_child(),right_child()))',
           '(fun _ -> reserve_trace 4; Branch(left_child(),right_child()))')
    e=t/'src/engine.ml'
    change(e,'  old : edge array;', '  mutable old : edge array;')
    change(e,'let finish_trace f =','let finish_dynamic_trace f =')
    change(e,'let node_find id =','''let reserve_trace width =
  match !e.stack with
  | f :: _ when f.opos = 0 ->
      if Array.length f.old = 0 then f.old <- Array.make width detached
      else if Array.length f.old <> width then failwith "layout width"
  | _ -> failwith "layout entry"

let finish_trace f =
  if f.opos <> Array.length f.old then failwith "incomplete layout";
  f.old

let node_find id =''')
    change(e,'''      let i = reusable f target in
      if i < 0 then fresh_edge ?meta_begin target target_meta action
      else begin
        let x = f.old.(i) in''','''      let i = f.opos in
      let x = f.old.(i) in
      if x == detached then fresh_edge ?meta_begin target target_meta action
      else begin
        if x.target != target || x.hist != pending_hist then failwith "layout mismatch";''')
    change(e,'        trace_push x;','        (* Already in its final position. *)')
    change(e,'match en.stack with _ :: _ -> trace_push x | [] -> ()','''match en.stack with
   | f :: _ ->
       if f.opos >= Array.length f.old then failwith "layout overflow";
       f.old.(f.opos) <- x;
       f.opos <- f.opos + 1
   | [] -> ()''')

def inline(t):
    # Share whole-value tags. Projections retain their path. The extra field
    # takes an immediate sentinel for puts, pending forces and retired edges.
    e=t/'src/engine.ml'
    def sub(a,b,n=1): change(e,a,b,n)
    sub('mutable action : action;', 'mutable action : action; mutable seen : value;')
    sub('of value * Proj.t','of Proj.t',2)
    sub('let detached =','''let empty_seen = Obj.repr ()
let get_all = Get []
let force_all = Forced []
let detached =''')
    sub('action = Forcing [];','action = Forcing []; seen = empty_seen;')
    sub('Get (v, p) -> A_get (History.show v','Get p -> A_get (History.show x.seen')
    sub('Forced (v, p) -> A_force (body_of x.target, History.show v','Forced p -> A_force (body_of x.target, History.show x.seen')
    sub('x.action <- gone','x.seen <- empty_seen; x.action <- gone',3)
    sub('target_meta action','target_meta action seen',4)
    sub('x.action <- action;', 'x.action <- action; x.seen <- seen;')
    sub('      action;\n      hist =','      action; seen;\n      hist =')
    sub('Get (seen, p) ->','Get p -> let seen = edge.seen in',2)
    sub('Forced (seen, p) ->','Forced p -> let seen = edge.seen in')
    sub('(Put node) in','(Put node) empty_seen in',2)
    sub('else 0) witness in','else 0) witness empty_seen in')
    sub('(Get (part, p)) in','(if p=[] then get_all else Get p) part in')
    sub('(Forced (seen, proj))','(if proj=[] then force_all else Forced proj) seen')
    sub('(Forcing proj) in','(Forcing proj) empty_seen in')
    sub('Forced (_, []) -> demand.action <- Forced (v, [])','Forced [] -> demand.action <- force_all; demand.seen <- v')
    sub('Forced (_, p) -> demand.action <- Forced ((match Proj.apply p v with Some y -> y | None -> v), p)',
        'Forced p -> demand.action <- Forced p; demand.seen <- (match Proj.apply p v with Some y -> y | None -> v)')

variants=['bound','layout','inline','both']
def main(t,side):
    source=t/'source'
    source.mkdir()
    copy_tree(source)
    emit(source)
    prepare(source)
    clean={}
    audit={}
    for c in variants:
        d=t/c
        shutil.copytree(source,d,ignore=shutil.ignore_patterns('_build'))
        if c in ('layout','both'): layout(d)
        if c in ('inline','both'): inline(d)
        clean[c]=t/(c+'.exe')
        shutil.copy2(dune(d,exe),clean[c])
        shutil.copy2(source/"src/engine.ml",d/"src/engine.ml")
        shutil.copy2(source/blocks/"matrix.ml",d/blocks/"matrix.ml")
        probes(d)
        if c in ("layout","both"): layout(d)
        if c in ("inline","both"): inline(d)
        audit[c]=dune(d,exe)
    for n in (128,512):
        for c in ['adapton']+variants:
            path=t/(c+'.json')
            trial(clean.get(c,clean['bound']),n,side,12345,
                  'adapton' if c=='adapton' else 'bound','trace',path)
            assert path.stat().st_size>100
            run('cmp',t/'adapton.json',path)
            print('MATCH',n,side,c,path.stat().st_size,flush=True)
        for seed in range(12345,12348):
            for c in variants:
                a=trial(audit[c],n,side,seed,'bound','check')
                if c=='bound': baseline=a
                assert [r[:4] for r in a]==[r[:4] for r in baseline]
                save(n,side,seed,c,-1,a)
            for rep in range(8):
                j=(seed+rep)%4
                order=variants[j:]+variants[:j]
                if rep>=4: order.reverse()
                for c in order:
                    save(n,side,seed,c,rep,trial(clean[c],n,side,seed,'bound','time'))

if __name__=='__main__':
    assert sys.argv[1] in ('A','B')
    with tempfile.TemporaryDirectory() as tmp: main(Path(tmp),sys.argv[1])
