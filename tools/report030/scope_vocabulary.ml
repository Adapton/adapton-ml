(* Changing bindings, fixed positions. Names are interned integer IDs.
   A sparse edit replaces a binder with a new spelling, or omits it in
   the control. Restore the original program before the next edit. *)
open Adapton
let mode = args.(1)
let n,k,seed,width = int_of_string args.(2),int_of_string args.(3),
                     int_of_string args.(4),int_of_string args.(6)
let changing = args.(7)="rename"
let rng = Stdlib.Random.State.make [|seed|]
let rand n = Stdlib.Random.State.int rng n
let program = Array.init n (fun i ->
  if i<width then i,1 else
  let key = rand width in key,(if rand 8=0 then 1+rand 2 else 0))
let starts = Array.of_list (Stdlib.List.filter (fun i ->
  i=0 || Symbol.whole_level (Symbol.text ("L"^string_of_int(i+1)))>=k)
  (Stdlib.List.init n Fun.id))
let m = Array.length starts
let edits = Array.init 64 (fun j ->
  let stride = (n-width)/64 in
  let p = width + j*stride + rand (stride-2) in
  let old = rand width in
  program.(p) <- old,1+rand 2;
  program.(p+1) <- old,0;
  program.(p+2) <- width+j,0;
  p)
let new_key = Array.make n (-1)
let () = Array.iteri (fun j p -> new_key.(p) <- width+j) edits
(* Some new spellings are also used well beyond the edited chunk. *)
let () = Array.iteri (fun j p ->
  let q = p+1536 in
  if j mod 4=0 && q<n && new_key.(q)<0 && new_key.(q-1)<0 && new_key.(q-2)<0 then
    program.(q) <- width+j,0) edits
let owner = Array.make n 0
let chunks = Array.mapi (fun j a ->
  let b = if j+1=m then n else starts.(j+1) in
  Array.fill owner a (b-a) j; a,Array.sub program a (b-a)) starts

(* The environment grows only if a new binding reaches the chunk.
   A use outside the array is unresolved. A restore can shrink it. *)
(* The caller observes uses, never a final environment. Compute the
   last use after the clock starts, without looking at the edit stream.
   Only trim trailing extension slots. An edit to uses needs a new index. *)
let trim = args.(5)="projected-cut" || args.(5)="peer-cut"
let last = Hashtbl.create 1
let prepare () =
  if trim then Array.iteri (fun i (key,op) ->
    if op=0 && key>=width then Hashtbl.replace last key i) program
let initial = Array.make width 0
let check prev (a,body,edit) =
  count body;
  let len = if changing && edit>=0 then max (Array.length prev) (new_key.(edit)+1)
            else Array.length prev in
  let env = Array.make len 0 in
  Array.blit prev 0 env 0 (Array.length prev);
  let out = Array.mapi (fun j (key,op) ->
    let i=a+j in
    if op=0 then (if key<len then env.(key) else 0)
    else (
      if i<>edit || changing then
        env.(if i=edit then new_key.(i) else key) <- (if op=1 then i+1 else -(i+1));
      0)) body in
  if not trim || len=width then env,out else (
    let keep = ref len in
    while !keep>width &&
      Option.value ~default:(-1) (Hashtbl.find_opt last (!keep-1)) < a+Array.length body
    do decr keep done;
    (if !keep=len then env else Array.sub env 0 !keep),out)
let compute before src = check (get before) (get src)
let fresh () =
  let omitted = ref (-1) and out = Array.make m [||] in
  let ask () =
    let env = ref initial in
    Array.iteri (fun j (a,b) ->
      let x = if !omitted>=0 && owner.(!omitted)=j then !omitted else -1 in
      let next,v = check !env (a,b,x) in env:=next; out.(j)<-v) chunks in
  (fun _ x->omitted:=x),ask,(fun () -> out)
(* Independent whole-program oracle, tracking positions in a hash table. *)
let verify edit output =
  let last = Hashtbl.create width in
  Array.iteri (fun i (key,op) ->
    let expected =
      if op=0 then
        match Hashtbl.find_opt last key with
        | None -> 0
        | Some p -> if snd program.(p)=1 then p+1 else -(p+1)
      else (
        if i<>edit then Hashtbl.replace last key i
        else if changing then Hashtbl.replace last (width + (i-width)/((n-width)/64)) i;
        0) in
    let j = owner.(i) in
    assert (output.(j).(i-starts.(j))=expected)) program

module I = Incremental.Make ()
type tree = Leaf of int array | Pair of tree * tree
let peer () =
  I.State.set_max_height_allowed I.State.t 8192;
  let inputs = Array.map (fun (a,b) -> I.Var.create (a,b,-1)) chunks in
  let env = ref (I.const initial) in
  let leaves = Array.map (fun src ->
    let checked = I.map2 !env (I.Var.watch src) ~f:check in
    let next = I.map checked ~f:fst in
    I.set_cutoff next (I.Cutoff.of_compare Stdlib.compare);
    env := next;
    I.map checked ~f:(fun (_,r) -> Leaf r)) inputs in
  let rec join a b =
    if b-a=1 then leaves.(a) else
    let mid=(a+b)/2 in
    I.map2 (join a mid) (join mid b) ~f:(fun l r -> Pair(l,r)) in
  let root=I.observe (join 0 m) in
  let edit j x=let a,b=chunks.(j) in I.Var.set inputs.(j) (a,b,x) in
  let ask ()=I.stabilize (); ignore(I.Observer.value_exn root) in
  let inspect ()=
    let rec flatten t acc=match t with
      | Leaf r -> r::acc
      | Pair(l,r) -> flatten l (flatten r acc) in
    Array.of_list (flatten (I.Observer.value_exn root) []) in
  edit,ask,inspect
