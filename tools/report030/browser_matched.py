"""Compare one eager reduction with balanced and level-shaped Incremental."""
import json
import subprocess as sp
import browser_eager
import browser_more as suite

methods = ['eager', 'peer', 'level']
# Both Incremental clients use these exact leaf and join operations.
peer = """
let shaped level chunks =
  let vars=Array.map (fun (_,b)-> I.Var.create b) chunks in
  let leaf a =
    I.map (I.Var.watch vars.(a)) ~f:(fun block->
      let r=reverse block in
      if Array.length r=0 then Empty else Chunk(fst chunks.(a),r)) in
  let join _ l r =
    I.map2 r l ~f:(fun r l->
      match r,l with Empty,v | v,Empty -> v | _ -> Node(r,l)) in
  let rec balanced a b =
    if b-a=1 then leaf a else
    let mid=(a+b)/2 in
    let l=balanced a mid in
    let r=balanced mid b in
    join mid l r in
  let root=I.observe (if level then Eager.fold_shape chunks leaf join
                      else balanced 0 (Array.length chunks)) in
"""
# Independent reference tree, including equal-level tie breaking.
check = """
   if e=0 then (
     let rec oracle a b =
       if a+1=b then [a] else (
         let level i=Symbol.level(fst chunks.(i)) in
         let mid=ref (a+1) in
         for i=a+2 to b-1 do if level i>=level !mid then mid:=i done;
         (- !mid)::(oracle a !mid @ oracle !mid b)) in
     assert(Eager.fold_shape chunks (fun i->[i]) (fun i l r->(-i)::(l@r))
            = oracle 0 !count));
"""


def code(kind):
    s = browser_eager.code(kind)
    a = s.index('let peer chunks =')
    b = s.index('  let edit j x=', a)
    c = s.index('let trial mode', b)
    s = s[:a]+s[s.index('module Eager =', b):c]+peer+s[b:s.index('module Eager =', b)]+s[c:]
    dispatch = 'if args.(5)="peer" then peer else if inc then incremental else plain'
    assert s.count(dispatch)==1 and s.count('let ys=inspect()in')==1
    return s.replace(dispatch, 'if args.(5)="level" then shaped true else if args.(5)="peer" then shaped false else if inc then incremental else plain').replace('let ys=inspect()in', check+'let ys=inspect()in')


def native(methods=methods, generator=code):
    from browser import native as header, root, directory
    work = root/directory
    (work/'matched.ml').write_text(header+generator('reverse'))
    (work/'dune').write_text('(executable (name matched) (libraries adapton incremental mtime.clock.os))')
    target = directory/'matched.exe'
    sp.run(['dune','build','--profile','release',str(target)],cwd=root,check=True)

    def run(m, mode):
        return sp.check_output([root/'_build/default'/target, mode,'50000',str(seed),'0',m],text=True).strip()

    for seed in (12345,12346,12347):
        schedules = [run(m,'check') for m in methods]
        assert len(set(schedules))==1
        print('NATIVE_CHECK',json.dumps([seed,list(map(int,schedules[0].split(',')))]))
        for r in range(2*len(methods)):
            pos = (r+seed)%len(methods)
            for m in methods[pos:]+methods[:pos]:
                v = list(map(int,run(m,'time').split()))
                assert len(v)==129 and v==sorted(v) and v[0]>0
                print('NATIVE',json.dumps(['reverse',50000,seed,r,m,v],separators=(',',':')))


if __name__ == '__main__':
    suite.main('reverse', methods=methods, generator=code)
    native()
