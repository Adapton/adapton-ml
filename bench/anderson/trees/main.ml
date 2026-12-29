(* Ordered rooted forests with Euler-tour splices. See docs/anderson/trees. *)
open Adapton
external now : unit -> int = "anderson_ns"

let page = 64
let stop = (1 lsl 22) - 1
type query = {start:int; finish:int; level:int; base:int; hashed:bool;
              policy:int; scope:int; offset:int}
type segment = {next:int; len:int; sum:int; balance:int; peak:int; depth:int; height:int}

let boundary i q =
  if i mod page <> 0 then false else
  let p = i / page in
  let x = if q.hashed then (
    let z = ((p+9100)*0x9e3779b1) land 0xffffffff in
    z lxor (z lsr 16)) else p in
  x land ((1 lsl q.level)-1) = 0

let rec contract q = fold None q
and cluster pages q =
  if Option.is_some pages || (q.policy = 2 && q.level > q.base) then fold pages q
  else
    let key = if q.policy = 1 then q.offset else q.start in
    let name = ((q.scope*64+q.level+1) lsl 22) + key in
    memo (Symbol.nat name) contract q
and fold pages q =
  let cursor = ref q.start and len = ref 0 and sum = ref 0 in
  let balance = ref 0 and peak = ref 0 and depth = ref 0 and height = ref 0 in
  let more = ref true in
  while !more do
    if q.level = q.base then (
      let id = !cursor/page in
      let block = match pages with
        | Some flat -> flat.(id)
        | None -> get (cell_at (Symbol.nat id)) in
      let inside = ref true in
      while !inside do
        let token = block.(!cursor mod page) in
        let w = (token land 1023) - 512 in
        sum := !sum + Int.max w 0;
        balance := !balance + w;
        peak := Int.max !peak !balance;
        depth := !depth + (if w > 0 then 1 else -1);
        height := Int.max !height !depth;
        incr len;
        cursor := token lsr 10;
        inside := !cursor <> q.finish && !cursor/page = id && !cursor mod page <> 0
      done)
    else (
      let offset = if q.policy = 1 then q.offset + !len else 0 in
      let b = cluster pages {q with start= !cursor; level=q.level-1; offset} in
      peak := Int.max !peak (!balance + b.peak);
      height := Int.max !height (!depth + b.height);
      depth := !depth + b.depth;
      balance := !balance + b.balance;
      sum := !sum + b.sum;
      len := !len + b.len;
      cursor := b.next);
    more := !cursor <> q.finish && (q.level >= 18 || not (boundary !cursor q))
  done;
  {next= !cursor; len= !len; sum= !sum; balance= !balance;
   peak= !peak; depth= !depth; height= !height}

let () =
  let arg i = int_of_string Sys.argv.(i) in
  let policy = arg 1 and base = arg 2 and hashed = arg 3 = 1 in
  let demand = arg 4 and counts = arg 5 = 1 in
  let next () = int_of_string (read_line ()) in
  let triple _ = let a = next () in let b = next () in a,b,next () in
  let n = next () in
  assert (4096 <= n && n <= 1048576 && n land (n-1) = 0);
  let roots = Array.init 8 triple in
  let edits = Array.init (next ()) triple in
  let weights = really_input_string stdin (2*n) in
  let prev = Array.make (2*n) stop in
  let pages = Array.init (2*n/page) (fun p ->
    Array.init page (fun j ->
      let i = p*page+j in
      let dest = if (i+1) mod (n/4) = 0 then stop else i+1 in
      if dest <> stop then prev.(dest) <- i;
      (dest lsl 10) + 384 + Char.code weights.[i])) in
  set_mode (if counts then Performance else Timing);
  let rows = Array.init (Array.length edits + 1) (fun step ->
    if counts then reset_stats ();
    let start = now () in
    if step = 0 && policy <> 0 then
      Array.iteri (fun i p -> ignore (cell (Symbol.nat i) p)) pages;
    if step > 0 then (
      let a,b,dest = edits.(step-1) in
      let after i = pages.(i/page).(i mod page) lsr 10 in
      let tail = if dest = stop then stop else after dest in
      let changes = Stdlib.List.filter (fun (i,_) -> i <> stop)
          [prev.(a),after b; dest,a; b,tail] in
      prev.(a) <- dest;
      let dirty = ref [] in
      Stdlib.List.iter (fun (i,j) ->
        let p = i/page in
        if not (Stdlib.List.mem p !dirty) then (
          dirty := p :: !dirty;
          if policy <> 0 then pages.(p) <- Array.copy pages.(p));
        let slot = i mod page in
        pages.(p).(slot) <- (pages.(p).(slot) land 1023) + (j lsl 10);
        if j <> stop then prev.(j) <- i) changes;
      if policy <> 0 then
        Stdlib.List.iter (fun p -> put (cell_at (Symbol.nat p)) pages.(p))
          (Stdlib.List.rev !dirty));
    let answers = Array.make (5*demand) 0 in
    for r = 0 to demand-1 do
      let root,mark,close = roots.(r) in
      for j = 0 to 1 do
        let scope = if policy = 1 || policy = 4 then 2*r+j else if j=0 then 0 else r+1 in
        let q = {start=(if j=0 then root else mark);
                 finish=(if j=0 then stop else close);
                 level=(if base=32 then 32 else 18);
                 base; hashed; policy; scope; offset=0} in
        let s = cluster (if policy=0 then Some pages else None) q in
        if j=0 then (
          assert (s.balance=0 && s.depth=0);
          answers.(5*r) <- s.len/2;
          answers.(5*r+1) <- s.sum;
          answers.(5*r+2) <- s.peak;
          answers.(5*r+3) <- s.height)
        else answers.(5*r+4) <- s.sum
      done
    done;
    let ns = now () - start in
    let work = if counts then (
      let s = stats () in s.misses,s.reevaluations,s.repair_checks,s.gets)
      else 0,0,0,0 in
    ns,work,answers) in
  Array.iter (fun (ns,(m,r,c,g),answers) ->
    Printf.printf "%d,%d,%d,%d,%d" ns m r c g;
    Array.iter (Printf.printf ",%d") answers;
    print_newline ()) rows
