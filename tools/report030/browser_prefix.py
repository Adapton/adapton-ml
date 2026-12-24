"""Replay Report 030 partial demands in native OCaml and js_of_ocaml."""
import sys
from browser_sort import main, generator, root

# Keep original values and positions. Every packed comparison key is below
# 137 * 100000**2 < 2**53, exactly representable on both targets.
trial = """
let checking = args.(4)="check"
let () = set_mode Timing
let gold = Array.map snd raw
let () = Gc.full_major()
let start = now()
let trial edit ask inspect =
 let times = Array.make 129 0. in
 for i=0 to 128 do
   if i>0 then (let p,x=edits.(i-1) in edit p x);
   let answer=Sys.opaque_identity(ask()) in
   times.(i) <- 1e6 *. (now() -. start);
   if checking then (
     if i>0 then (let p,x=edits.(i-1) in gold.(p)<-x);
     let actual = inspect answer in
     if Array.length actual < rank then failwith "short prefix";
     let v,p=actual.(rank-1) in
     let pivot=pack v p in
     let limit=Array.fold_left (fun b c->if c>pivot then min b c else b) infinity cuts in
     (* An ordered subset of distinct source slots below the next original
        cut must be the whole stable prefix if no eligible slot is missing. *)
     let count=ref 0 in
     Array.iteri (fun j x -> if pack x j < limit then incr count) gold;
     if !count <> Array.length actual then failwith "wrong length";
     Array.iteri (fun j ((x,p) as entry) ->
       if x<>gold.(p) || pack x p >= limit || (j>0 && actual.(j-1)>=entry)
       then failwith (Printf.sprintf "wrong item at edit %d position %d" i j)) actual)
 done;
 if checking then (
   let b=Buffer.create 1000000 in
   Array.iter (fun (s,x)-> Printf.bprintf b "%d,%d;" x (Symbol.whole_level s)) raw;
   Array.iter (fun (p,x)-> Printf.bprintf b "%d,%d;" p x) edits;
   publish (Buffer.contents b))
 else publish (String.concat " " (Array.to_list (Array.map (Printf.sprintf "%.0f") times)))
"""


def source():
    src = root/'tools/report030/demand'
    sorts = (src/'sorts.ml').read_text()
    driver = (src/'demand.ml').read_text()
    driver = driver[:driver.index('let checking=')] + trial + driver[driver.index('let unpack tree='):]
    # Fresh and its prefix helper are outside this three-way comparison.
    sorts = sorts[:sorts.index('let prefix a cuts')] + sorts[sorts.index('module First='):]
    sorts = sorts.replace('let n=100000','let n=100000\nlet pack x i = float x *. float n +. float i')
    sorts = sorts.replace('Int.max ', 'Float.max ').replace('Int.min ', 'Float.min ')
    sorts = sorts.replace('snd b.base.(0)*n+start','pack (snd b.base.(0)) start')
    sorts = sorts.replace('x*n+start+j','pack x (start+j)').replace('ask "fallback" max_int','ask "fallback" infinity')
    driver = driver.replace('Random.', 'Portable.').replace('|"fresh"->fresh()', '')
    driver = driver.replace('v*n+Filter.slot s','v,Filter.slot s')
    driver = driver.replace('trial edit ask (Array.map(fun(x,s)->x*n+Filter.slot s))',
                            'trial edit ask (Array.map(fun(x,s)->x,Filter.slot s))')
    driver = driver.replace('x*n+i','pack x i').replace('stop=ref max_int','stop=ref infinity')
    driver = driver.replace('x*n+Filter.slot s','pack x (Filter.slot s)').replace(')max_int cuts',')infinity cuts')
    # The first chunk uses a (value,symbol) bound. Fractional demand
    # uses the packed bound. Pass both so neither has to be truncated.
    driver = driver.replace('let cutoff=if fraction=0 then max_int else if fraction=100 then max_int else stop()',
                            'let cutoff=if fraction=0 then infinity else stop()')
    driver = driver.replace('fun bound->\n   cutoff_run', 'fun (bound,limit)->\n   cutoff_run')
    driver = driver.replace('<fst bound then','<limit then')
    driver = driver.replace('build (if fraction=0 then lo else (cutoff,snd top))','build (lo,cutoff)')
    driver = driver.replace('build hi)', 'build (hi,infinity))')
    assert '*n+' not in driver+sorts and 'I.set_cutoff node' in driver
    return (generator+'\nmodule Sorts = struct\n'+sorts+'\nend\n'+driver).replace('Sys.argv','args')


if __name__ == '__main__':
    demand = sys.argv[1]
    assert demand in ('first','10','25','50')
    print('PREFIX', demand)
    main(source, demand)
