(* Dynamic comb forest. Protocol and naming policies in docs/anderson/forest. *)
open Adapton
external now : unit -> int = "anderson_ns"

let stop = 1 lsl 24
let block = 64
type args = {start:int; level:int; base:int; random:bool; policy:int; position:int}
type summary = {next:int; blocks:int; path:int; total:int}

let height i random =
  let x = if random then (
    let z = ((i+9100) * 0x9e3779b1) land 0xffffffff in
    z lxor (z lsr 16)) else i in
  let rec zeros x n =
    if x land 1 = 1 || n = 32 then n else zeros (x lsr 1) (n+1)
  in zeros x 0

(* Consume blocks until the next survivor at this level. *)
let fold link child a =
  let cursor = ref a.start and blocks = ref 0 and path = ref 0 and total = ref 0 in
  let more = ref true in
  while !more do
    let i = !cursor in
    if a.level = a.base then (
      for v = i*block to (i+1)*block-1 do
        let spine = (37*v+11) mod 251 in
        path := !path + spine;
        total := !total + spine + (71*v+13) mod 257
      done;
      cursor := link i;
      incr blocks)
    else (
      let position = if a.policy = 1 then a.position + !blocks else a.position in
      let s = child {a with start=i; level=a.level-1; position} in
      cursor := s.next;
      blocks := !blocks + s.blocks;
      path := !path + s.path;
      total := !total + s.total);
    more := !cursor <> stop && height !cursor a.random < a.level
  done;
  {next= !cursor; blocks= !blocks; path= !path; total= !total}

let rec fresh links a = fold (Array.get links) (fresh links) a
let rec contract a = fold (fun i -> get (cell_at (Symbol.nat i))) cluster a
and cluster a =
  if a.policy = 2 && a.level > a.base then contract a else
  let key = if a.policy = 1 then a.position else a.position + a.start in
  memo (Symbol.nat ((a.level+1)*stop+key)) contract a

let () =
  let arg i = int_of_string Sys.argv.(i) in
  let policy = arg 1 and base = arg 2 and random = arg 3 = 1 in
  let demand = arg 4 and counts = arg 5 = 1 in
  let next () = int_of_string (read_line ()) in
  let n = next () in
  assert (n >= 256 && n <= 16384 && n land (n-1) = 0);
  assert (policy <= 4 && demand <= 8 && (base <= 8 || (base = 32 && policy = 0)));
  let len = n/8 in
  let links = Array.init n (fun i -> if (i+1) mod len = 0 then stop else i+1) in
  let edits = Array.init (next ()) (fun _ -> let a = next () in a, next ()) in
  let rec bits x = if x = 0 then 0 else 1 + bits (x lsr 1) in
  let top = bits n + 1 in
  set_mode (if counts then Performance else Timing);
  let rows = Array.init (Array.length edits + 1) (fun step ->
    if counts then reset_stats ();
    let start = now () in
    if step = 0 && policy > 0 then
      Array.iteri (fun i x -> ignore (cell (Symbol.nat i) x)) links;
    if step > 0 then (
      let a,b = edits.(step-1) in
      let tmp = links.(a) in
      links.(a) <- links.(b);
      links.(b) <- tmp;
      if policy > 0 then (
        put (cell_at (Symbol.nat a)) links.(a);
        put (cell_at (Symbol.nat b)) links.(b)));
    let answers = Array.make (3*demand) 0 in
    for q = 0 to demand-1 do
      for j = 0 to 1 do
        let position = if policy = 1 || policy = 4 then (2*q+j)*n else 0 in
        let a = {start=q*len+j*(len/2);level=max top base;base;random;policy;position} in
        let s = if policy = 0 then fresh links a else cluster a in
        assert (s.next = stop);
        if j = 0 then answers.(3*q) <- s.path;
        answers.(3*q+j+1) <- s.total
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
