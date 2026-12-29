
let args = Sys.argv
let now () = Mtime.Span.to_float_ns (Mtime_clock.elapsed ()) *. 1e-9
let publish = print_endline
let () = let b=ref false in assert (b:=true;true); if not !b then failwith "assertions off"
module Adapters = struct
(* Fixed graph controls for the Report 030 peer code. Create a new
   instance inside the timed constructor. Both use the peer's operators,
   output representation and wiring, including the environment chain. *)
open Adapton

module Fixed () = struct
  let next = ref 0
  let name () = incr next; Symbol.nat !next
  module Var = struct
    let create x = cell (name ()) x
    let watch v = thunk (name ()) get v
    let set = put
  end
  let const v = thunk (name ()) Fun.id v
  let map x ~f = thunk (name ()) (fun () -> f (force x)) ()
  let map2 x y ~f = thunk (name ()) (fun () ->
    let a = force x in f a (force y)) ()
  let all xs = thunk (name ()) (fun () -> Stdlib.List.map force xs) ()
  let structural t = t (* The ordinary engine compares structurally. *)
  let observe t = t
  let stabilize () = ()
  module Observer = struct let value_exn = force end
end

module Scheduled () = struct
  let r = Standing.create ~clock:(Symbol.text "clock")
  let group = Standing.group ()
  module Var = struct
    let create v = Standing.input r v
    let watch = Standing.watch
    let set = Standing.set
  end
  let const v = Var.watch (Var.create v)
  let map = Standing.map
  let map2 = Standing.map2
  let all = Standing.all
  let structural t = Standing.set_equal t (fun a b -> compare a b = 0); t
  let observe t = Standing.observe group (Standing.thunk ~name:(Symbol.text "result") t)
  let stabilize () = Standing.stabilize group
  module Observer = struct let value_exn = Standing.value end
end

end
let samples = ref [||]
(* Paired one- and eight-spelling workloads. Every slot and edit has a stable index. *)
open Adapton
let arg i=int_of_string args.(i)
let mode,n,k,seed,_client,width=args.(1),arg 2,arg 3,arg 4,args.(5),arg 6
let rng=Stdlib.Random.State.make [|seed|]
let rand n=Stdlib.Random.State.int rng n
let keys=Array.init width(fun i->Symbol.text("x"^string_of_int i))
(* 0 use, 1 int binder, 2 bool binder. Draw a spelling even for the control. *)
let program=Array.init n(fun i->
 if i<8 then i mod width,1 else
 let key=rand 8 mod width in
 key,(if rand 8=0 then 1+rand 2 else 0))
let sym i=Symbol.text ("L"^string_of_int(i+1))
let starts=Array.of_list(Stdlib.List.filter(fun i->i=0||Symbol.whole_level(sym i)>=k)(Stdlib.List.init n Fun.id))
let m=Array.length starts
let owner=Array.make n 0
let chunks=Array.mapi(fun j a->
 let b=if j+1=m then n else starts.(j+1)in
 Array.fill owner a (b-a) j; a,Array.sub program a (b-a))starts
let candidates=Array.of_list(Stdlib.List.filter(fun i->i>=8&&snd program.(i)<>0)(Stdlib.List.init n Fun.id))
let edits=Array.init 64(fun _->candidates.(rand(Array.length candidates)))
let check read (a,body,omit)=
 let local=Array.make width 0 and changed=ref 0 in
 let result=Array.mapi(fun j (key,op)->
  let i=a+j in
  if i=omit then 0
  else if op=0 then (
    if local.(key)=0 then local.(key)<-read key;
    local.(key))
  else (changed:= !changed lor (1 lsl key);
        local.(key)<-(if op=1 then i+1 else -(i+1));0))body in
 !changed,local,result
let name s a=Symbol.text(s^string_of_int(a+1))
let visited = ref []
let step read publish before _ (src,dst)=
 let ((a,_,_)as input)=get src in
 if mode="check" then visited:=a:: !visited;
 let env=get before in
 let mask,values,result=check (read env) input in
 put dst result;
 if mask=0 then env else publish a env mask values
let has mask i=mask land (1 lsl i)<>0
let direct a env mask values=
 Array.mapi(fun i old->if has mask i then
   cell(Symbol.call(name "export" a) keys.(i))values.(i) else old)env
(* D1 batch. Write each changed leaf and its parent once. *)
let general a env mask values=
 let open Hash_trie in
 let name=name "context" a in
 let leaf bit old=
  let edits=ref [] in
  Array.iteri(fun i key->if has mask i && Hash_trie.bit key 0=bit
    then edits:=(key,values.(i)):: !edits)keys;
  if !edits=[] then old,0 else
  match get old with
  | Leaf(n,xs)->
    let ys=Stdlib.List.fold_left(fun acc (key,v)->update key (Set v) acc)xs !edits in
    let m=Stdlib.List.length ys in
    cell(node_name name (if bit=0 then "/0" else "/1")) (Leaf(m,ys)),m-n
  | _->assert false in
 match get env.root with
 | Branch(n,l,r)->
   let l,dl=leaf 0 l in let r,dr=leaf 1 r in
   {name;depth=1;root=cell(node_name name "/")(Branch(n+dl+dr,l,r))}
 | _->assert false
let lookup env i=Option.get(Hash_trie.find env keys.(i))
let read env i=get env.(i)
let requested = args.(5)
let ordered = requested="sd-general" || requested="sd-bespoke"
let ordinary = match requested with
 | "sd-general" -> "general" | "sd-bespoke" -> "bespoke" | other -> other
let calls = ref []
let incremental init f=
 let items=Array.map(fun(a,b)->sym a,(cell(name "src" a)(a,b,-1),cell_at(name "out" a)))chunks in

 let ask =
  if ordered then (
    let group = Standing.group () in
    ignore (Standing.loop group ~name:(Symbol.text "scope") items ~init f);
    fun () -> Standing.stabilize group)
  else (
    let lp=Loop.make ~name:(Symbol.text "scope") items ~init f in
    fun () -> ignore(force(Option.get lp.root))) in
 let edit j x=let a,b=chunks.(j) in poke (fst(snd items.(j))) (a,b,x) in

 let inspect ()=Array.map(fun(_,(_,dst))->Option.get(peek dst))items in
 edit,ask,inspect
let fresh ()=
 let omit=ref (-1) and out=Array.make m [||] in
 let ask ()=let env=Array.make width 0 in Array.iteri(fun j(a,b)->
   let mask,u,r=check (Array.get env) (a,b,!omit) in
   Array.iteri(fun key value->if has mask key then env.(key)<-value)u;
   out.(j)<-r)chunks in
 (fun _ x->omit:=x),ask,(fun()->out)
(* Independent oracle, retaining the last source index of each spelling. *)
let verify omit outputs=
 let last=Array.make width (-1) in
 Array.iteri(fun i (key,op)->
  let expected=if i=omit then 0 else if op<>0 then(last.(key)<-i;0)
   else let p=last.(key) in if snd program.(p)=1 then p+1 else -(p+1) in
  let j=owner.(i) in assert(outputs.(j).(i-starts.(j))=expected))program
(* Optional edit selection only. Prefer binders reaching the most uses in later chunks. *)
let () =
  if args.(7)="reach" then (
    let last=Array.make width (-1) and count=Array.make n 0 in
    Array.iteri (fun i (key,op) ->
      if op<>0 then last.(key)<-i
      else let p=last.(key) in
        if owner.(i)<>owner.(p) then count.(p)<-count.(p)+1) program;
    let ranked=Array.copy candidates in
    Array.stable_sort (fun a b -> compare count.(b) count.(a)) ranked;
    Array.blit ranked 0 edits 0 (Array.length edits))
(* Adapter for Report 026. Share its checker, source chunks and verification. *)
module I = Incremental.Make ()
type tree = Leaf of int array | Pair of tree * tree
module Mixed () = struct
  let r = Standing.create ~clock:(Symbol.text "clock")
  let group = Standing.group ()
  module Var = struct
    let create v = Standing.input r v
    let watch = Standing.watch
    let set = Standing.set
  end
  let const v = Var.watch (Var.create v)
  let map = Standing.map
  let map2 = Standing.map2
  let all = Standing.all
  let structural t = Standing.set_equal t (fun a b -> compare a b = 0); t
  let observe t = Standing.observe_export group ~name:(Symbol.text "result") t
  let stabilize () = Standing.stabilize group
  module Observer = struct let value_exn (_,obs) = Standing.value obs end
end

let period = int_of_string args.(8)
let panel = ref (fun () -> failwith "missing panel")
let editor = ref (fun () -> failwith "missing editor")
let checksum = ref 0
let rec count t a b j = match t with
 | Leaf r -> Array.fold_left (fun acc x -> if x<0 then acc+1 else acc) 0 r
 | Pair(l,r) -> let mid=(a+b)/2 in
   if j<mid then count l a mid j else count r mid b j
let peer () =
  I.State.set_max_height_allowed I.State.t 8192;
  let inputs = Array.map (fun (a,b) -> I.Var.create (a,b,-1)) chunks in
  let env = Array.init width (fun _ -> I.const 0) in
  let leaves = Array.map (fun src ->
    let before = I.all (Array.to_list env) in
    let checked = I.map2 before (I.Var.watch src) ~f:(fun old input ->
      check (Array.get (Array.of_list old)) input) in
    Array.iteri (fun i prev ->
      env.(i) <- I.map2 prev checked ~f:(fun v (mask,u,_) ->
        if has mask i then u.(i) else v)) env;
    I.map checked ~f:(fun (_,_,r) -> Leaf r)) inputs in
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
  editor := (fun () -> I.Observer.value_exn root);
  panel := !editor;
  edit,ask,inspect

let fixed () =
 let module I = Adapters.Fixed () in


  let inputs = Array.map (fun (a,b) -> I.Var.create (a,b,-1)) chunks in
  let env = Array.init width (fun _ -> I.const 0) in
  let leaves = Array.map (fun src ->
    let before = I.all (Array.to_list env) in
    let checked = I.map2 before (I.Var.watch src) ~f:(fun old input ->
      check (Array.get (Array.of_list old)) input) in
    Array.iteri (fun i prev ->
      env.(i) <- I.map2 prev checked ~f:(fun v (mask,u,_) ->
        if has mask i then u.(i) else v)) env;
    I.map checked ~f:(fun (_,_,r) -> Leaf r)) inputs in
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


let standing () =
 let module I = Mixed () in


  let inputs = Array.map (fun (a,b) -> I.Var.create (a,b,-1)) chunks in
  let env = Array.init width (fun _ -> I.const 0) in
  let leaves = Array.map (fun src ->
    let before = I.all (Array.to_list env) in
    let checked = I.map2 before (I.Var.watch src) ~f:(fun old input ->
      check (Array.get (Array.of_list old)) input) in
    Array.iteri (fun i prev ->
      env.(i) <- I.map2 prev checked ~f:(fun v (mask,u,_) ->
        if has mask i then u.(i) else v)) env;
    I.map checked ~f:(fun (_,_,r) -> Leaf r)) inputs in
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
  editor := (fun () -> I.Observer.value_exn root);
  let ordinary_panel = thunk (Symbol.text "panel") (fun () -> force (fst root)) () in
  panel := (fun () -> force ordinary_panel);
  edit,ask,inspect

module Direct () = struct
  let r = Standing.create ~clock:(Symbol.text "clock")
  let group = Standing.group ()
  module Var = struct
    let create v = Standing.input r v
    let watch = Standing.watch
    let set = Standing.set
  end
  let const v = Var.watch (Var.create v)
  let map = Standing.map
  let map2 = Standing.map2
  let all = Standing.all
  let structural t = Standing.set_equal t (fun a b -> compare a b = 0); t
  let observe t = Standing.observe_reader group t
  let stabilize () = Standing.stabilize group
  module Observer = struct let value_exn (_,obs) = Standing.value obs end
end

let via_export () =
 let module I = Mixed () in


  let inputs = Array.map (fun (a,b) -> I.Var.create (a,b,-1)) chunks in
  let env = Array.init width (fun _ -> I.const 0) in
  let leaves = Array.map (fun src ->
    let before = I.all (Array.to_list env) in
    let checked = I.map2 before (I.Var.watch src) ~f:(fun old input ->
      check (Array.get (Array.of_list old)) input) in
    Array.iteri (fun i prev ->
      env.(i) <- I.map2 prev checked ~f:(fun v (mask,u,_) ->
        if has mask i then u.(i) else v)) env;
    I.map checked ~f:(fun (_,_,r) -> Leaf r)) inputs in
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
  editor := (fun () -> I.Observer.value_exn root);
  panel := (fun () -> force (fst root));
  edit,ask,inspect

let point = ref None
let indexed lazy_panel =
 let module I = Direct () in


  let inputs = Array.map (fun (a,b) -> I.Var.create (a,b,-1)) chunks in
  let env = Array.init width (fun _ -> I.const 0) in
  let leaves = Array.map (fun src ->
    let before = I.all (Array.to_list env) in
    let checked = I.map2 before (I.Var.watch src) ~f:(fun old input ->
      check (Array.get (Array.of_list old)) input) in
    Array.iteri (fun i prev ->
      env.(i) <- I.map2 prev checked ~f:(fun v (mask,u,_) ->
        if has mask i then u.(i) else v)) env;
    I.map checked ~f:(fun (_,_,r) -> Leaf r)) inputs in

  let _, get, read = Standing.observe_batch_reader I.group leaves in
  let read_panel =
    if lazy_panel then (
      let panels = Array.init m (fun j ->
        thunk (Symbol.tag (Symbol.nat j) "indexed-panel") (fun () -> read j) ()) in
      fun j -> force panels.(j))
    else get in

  let edit j x=let a,b=chunks.(j) in I.Var.set inputs.(j) (a,b,x) in
  let inspect () = Array.init m (fun j ->
    match get j with Leaf r -> r | Pair _ -> assert false) in
  point := Some (get, read_panel);
  edit, I.stabilize, inspect
let indexed_jsi () =
  I.State.set_max_height_allowed I.State.t 8192;
  let inputs = Array.map (fun (a,b) -> I.Var.create (a,b,-1)) chunks in
  let env = Array.init width (fun _ -> I.const 0) in
  let leaves = Array.map (fun src ->
    let before = I.all (Array.to_list env) in
    let checked = I.map2 before (I.Var.watch src) ~f:(fun old input ->
      check (Array.get (Array.of_list old)) input) in
    Array.iteri (fun i prev ->
      env.(i) <- I.map2 prev checked ~f:(fun v (mask,u,_) ->
        if has mask i then u.(i) else v)) env;
    I.map checked ~f:(fun (_,_,r) -> Leaf r)) inputs in

  let observers = Array.map (fun leaf -> I.observe leaf) leaves in
  let get j = I.Observer.value_exn observers.(j) in
  let read_panel = get in

  let edit j x=let a,b=chunks.(j) in I.Var.set inputs.(j) (a,b,x) in
  let inspect () = Array.init m (fun j ->
    match get j with Leaf r -> r | Pair _ -> assert false) in
  point := Some (get, read_panel);
  edit, I.stabilize, inspect
let via_direct () =
 let module I = Direct () in


  let inputs = Array.map (fun (a,b) -> I.Var.create (a,b,-1)) chunks in
  let env = Array.init width (fun _ -> I.const 0) in
  let leaves = Array.map (fun src ->
    let before = I.all (Array.to_list env) in
    let checked = I.map2 before (I.Var.watch src) ~f:(fun old input ->
      check (Array.get (Array.of_list old)) input) in
    Array.iteri (fun i prev ->
      env.(i) <- I.map2 prev checked ~f:(fun v (mask,u,_) ->
        if has mask i then u.(i) else v)) env;
    I.map checked ~f:(fun (_,_,r) -> Leaf r)) inputs in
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
  editor := (fun () -> I.Observer.value_exn root);
  let ordinary_panel = thunk (Symbol.text "panel") (fun () -> (fst root) ()) () in
  panel := (fun () -> force ordinary_panel);
  edit,ask,inspect

let via_local () =
 let module I = Mixed () in


  let inputs = Array.map (fun (a,b) -> I.Var.create (a,b,-1)) chunks in
  let env = Array.init width (fun _ -> I.const 0) in
  let leaves = Array.map (fun src ->
    let before = I.all (Array.to_list env) in
    let checked = I.map2 before (I.Var.watch src) ~f:(fun old input ->
      check (Array.get (Array.of_list old)) input) in
    Array.iteri (fun i prev ->
      env.(i) <- I.map2 prev checked ~f:(fun v (mask,u,_) ->
        if has mask i then u.(i) else v)) env;
    I.map checked ~f:(fun (_,_,r) -> Leaf r)) inputs in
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
  editor := (fun () -> I.Observer.value_exn root);
  panel := !editor;
  edit,ask,inspect


let jobs,changes,pushed,checks,outside_calls,batches,reads,panels,signals,calls_eq,reversals,drains =
 ref 0,ref 0,ref 0,ref 0,ref 0,ref 0,ref 0,ref 0,ref 0,ref 0,ref 0,ref 0
let stats=[jobs;changes;pushed;checks;outside_calls;batches;reads;panels;signals;calls_eq;reversals;drains]
let counts () =
 if ordinary="peer" then (
   let open I.State in
   [num_nodes_recomputed t;num_nodes_changed t;num_stabilizes t])
 else Stdlib.List.map (!) stats
let start_counts=ref []
module Prior = struct
module Engine = Adapton
(* A region has a fixed set of exports. Static heights avoid dynamic cycle
   checks. The ordinary thunk owns the ordered trace of boundary reads. *)
type boundary = Export | Local | Listening

type region = {
  engine : Engine.engine;
  clock : int Engine.cell;
  mutable boundary : boundary;
  mutable epoch : int;
  mutable sealed : bool;
  mutable running : bool;
  mutable broken : bool;
  mutable buckets : job list array;
  mutable buffer : job array;
  mutable used : int;
  mutable dense : bool;
  mutable high : int;
  mutable ready : int array;
  mutable sources : job list;
  mutable count : int;
}
and job = {
  region : region;
  rank : int;
  children : job list;
  mutable parents : job list;
  mutable active : bool;
  mutable selected : bool;
  mutable dirty : bool;
  mutable queued : bool;
  mutable run : unit -> bool;
}

type 'a t = { job : job; mutable cached : 'a option; mutable equal : 'a -> 'a -> bool }
type 'a input = { src : 'a t; pending : 'a ref }
type group = { state : Engine.engine; mutable roots : (unit -> unit) list }
type 'a observer = {
  group : group; read : unit -> 'a; demand : unit -> unit;
  detach : unit -> unit; mutable live : bool
}

let check r =
  if r.engine != !Engine.e || r.broken || r.running then
    invalid_arg "Standing: wrong engine, failed or reentrant region"

let editor r =
  check r;
  if r.engine.stack <> [] then invalid_arg "Standing: editor operation inside a thunk"

let create ~clock =
  let engine = !Engine.e in
  if engine.stack <> [] then invalid_arg "Standing.create inside a thunk";
  {engine; clock=Engine.cell clock 0; boundary=Export; epoch=0; sealed=false; running=false;
   broken=false; buckets=[||]; buffer=[||]; used=0; dense=true; high=(-1); ready=[||]; sources=[]; count=0}

(* One bit per height. Every parent has a strictly higher rank, so while
   draining we never need to revisit a completed word. Use 16 bits per
   word to keep every operation within the portable OCaml int range. *)
let capacity = 16

let init_buckets r height seed =
  r.buffer <- Array.make capacity seed;
  r.buckets <- Array.make (height+1) [];
  r.ready <- Array.make (1 + (height lsr 4)) 0

let mark r rank =
  let w = rank lsr 4 in
  r.ready.(w) <- r.ready.(w) lor (1 lsl (rank land 15))

let push_bucket r j =
  if r.buckets.(j.rank) = [] then mark r j.rank;
  r.buckets.(j.rank) <- j :: r.buckets.(j.rank);
  r.high <- max j.rank r.high

(* Descending height puts the next job at the end. New ties go after
   old ties, preserving the bucket queue's last-in-first-out order. *)
let rec insert buffer j i =
  if i > 0 && buffer.(i-1).rank < j.rank then (
    buffer.(i) <- buffer.(i-1);
    insert buffer j (i-1))
  else buffer.(i) <- j

let spill r j =
  r.dense <- true;
  for i=0 to r.used-1 do push_bucket r r.buffer.(i) done;
  r.used <- 0;
  push_bucket r j

let enqueue j =
  if j.active then j.dirty <- true;
  if j.active && j.selected && not j.queued then (
    let r = j.region in
    j.queued <- true;
    if r.dense then push_bucket r j
    else if r.used = capacity then spill r j
    else (
      insert r.buffer j r.used;
      r.used <- r.used+1))

let cached t = Option.get t.cached
let height t = t.job.rank
let evaluations r = r.count

let make region children compute =
  editor region;
  if region.sealed then invalid_arg "Standing: sealed region";
  let rank = Stdlib.List.fold_left (fun h j -> max h (j.rank+1)) 0 children in
  let job = {region; rank; children; parents=[]; active=false; selected=true; dirty=true; queued=false;
             run=(fun () -> false)} in
  let t = {job; cached=None; equal=(==)} in
  job.run <- (fun () ->
    job.dirty <- false;
    region.count <- region.count+1;
    let v = compute () in
    match t.cached with
    | Some old when t.equal old v -> false
    | _ -> t.cached <- Some v; true);
  t

let set_equal x equal =
  let r = x.job.region in
  editor r;
  if r.sealed then invalid_arg "Standing.set_equal: sealed region";
  x.equal <- equal

let input r v =
  let pending = ref v in
  {pending; src=make r [] (fun () -> !pending)}
let watch x = x.src

let set x v =
  let j = x.src.job in
  let r = j.region in
  editor r;
  if !(x.pending) != v then (
    x.pending := v;
    if j.active then (
      enqueue j;
      r.epoch <- r.epoch + 1;
      if r.boundary <> Local then (
        Engine.put r.clock r.epoch;
        if r.boundary = Listening then r.boundary <- Local)))

let import r read =
  let t = make r [] read in
  r.sources <- t.job :: r.sources;
  t

let map x ~f = make x.job.region [x.job] (fun () -> f (cached x))
let map2 x y ~f =
  if x.job.region != y.job.region then invalid_arg "Standing.map2: mixed regions";
  make x.job.region [x.job;y.job] (fun () -> f (cached x) (cached y))

let all = function
  | [] -> invalid_arg "Standing.all: empty"
  | x::_ as xs ->
      let r = x.job.region in
      let children = Stdlib.List.map (fun t ->
        if t.job.region != r then invalid_arg "Standing.all: mixed regions"; t.job) xs in
      make r children (fun () -> Stdlib.List.map cached xs)

let first_bit mask =
  let a = if mask land 255 = 0 then 8 else 0 in
  let b = if (mask lsr a) land 15 = 0 then a+4 else a in
  let c = if (mask lsr b) land 3 = 0 then b+2 else b in
  if (mask lsr c) land 1 = 0 then c+1 else c

(* At a fork no sibling can justify running a join above the next
   height. Stop after that single hop and queue its successors. This
   also bounds the call stack for nested forks. *)
let rec fan_out limit = function
  | [] -> ()
  | p :: rest ->
      (if p.selected && not p.queued &&
          (p.rank <= limit || (match p.children with [_] -> true | _ -> false))
       then (
         if p.run () then Stdlib.List.iter enqueue p.parents)
       else enqueue p);
      fan_out limit rest

(* A sole parent can inherit the original frontier. Taking a unary
   shortcut does not make another input to a later join ready. *)
let rec propagate limit j =
  if j.run () then
    match j.parents with
    | [p] when p.selected && not p.queued &&
        (p.rank <= limit || (match p.children with [_] -> true | _ -> false)) ->
        propagate limit p
    | [] -> ()
    | [p] -> enqueue p
    | parents -> fan_out (min limit (j.rank+1)) parents

let rec run_bucket r rank = function
  | [] -> ()
  | j :: rest ->
      j.queued <- false;
      let limit =
        if rest <> [] then -1
        else if r.high < 0 then max_int
        else rank + 1 in
      propagate limit j;
      run_bucket r rank rest

let drain_buckets r =
  let word = ref 0 in
  while !word lsl 4 <= r.high do
    let bits = r.ready.(!word) in
    if bits = 0 then incr word else (
      let i = (!word lsl 4) + first_bit bits in
      r.ready.(!word) <- bits land (bits-1);
      let jobs = r.buckets.(i) in
      r.buckets.(i) <- [];
      if i = r.high then r.high <- -1;
      run_bucket r i jobs)
  done;
  r.high <- -1

(* Opening goes straight to buckets. Later batches start small. A
   spill, even during propagation, moves all remaining work to buckets
   until the current drain finishes. Stale slots only reference jobs
   already retained by the fixed graph. *)
let drain r =
  while r.used > 0 do
    let i = r.used-1 in
    let j = r.buffer.(i) in
    r.used <- i;
    j.queued <- false;
    let limit =
      if i=0 then max_int
      else if r.buffer.(i-1).rank = j.rank then -1
      else j.rank+1 in
    propagate limit j
  done;
  if r.dense then (
    drain_buckets r;
    r.dense <- false)

let settle r result =
  check r;
  r.running <- true;
  try
    if r.boundary <> Local then ignore (Engine.get r.clock);
    (* Refresh every imported observation to rebuild this thunk's trace.
       Owned inputs are queued directly by set. *)
    Stdlib.List.iter enqueue r.sources;
    drain r;
    r.running <- false;
    cached result
  with exn ->
    r.running <- false; r.broken <- true; raise exn

(* Register each parent once, even when map2 or all repeats a child.
   Finish recursion before linking so any earlier link for this parent
   is still at the head of that child's list. *)
let link j =
  Stdlib.List.iter (fun child ->
    match child.parents with
    | p :: _ when p == j -> ()
    | _ -> child.parents <- j :: child.parents) j.children

let seal result =
  let r = result.job.region in
  editor r;
  if r.sealed then invalid_arg "Standing: already exported";
  r.sealed <- true;
  init_buckets r (height result) result.job;
  let rec activate j =
    if not j.active then (
      j.active <- true;
      Stdlib.List.iter activate j.children;
      link j;
      enqueue j) in
  activate result.job;
  r.sources <- Stdlib.List.rev (Stdlib.List.filter (fun j -> j.active) r.sources)

let thunk ~name result =
  let r = result.job.region in
  seal result;
  Engine.thunk name (fun () -> settle r result) ()

(* Each ordinary export needs its own read trace. Retain the union of
   both dependency sets, but only schedule work for the current force. *)
let pair ~left ~right a b =
  let r = a.job.region in
  editor r;
  if b.job.region != r || r.sealed || Symbol.equal left right then
    invalid_arg "Standing.pair: mixed regions, sealed region or duplicate name";
  r.sealed <- true;
  init_buckets r (max (height a) (height b)) a.job;
  let rec wire j =
    if not j.active then (
      j.active <- true;
      j.selected <- false;
      Stdlib.List.iter wire j.children;
      link j) in
  wire a.job;
  wire b.job;
  r.sources <- Stdlib.List.rev (Stdlib.List.filter (fun j -> j.active) r.sources);
  let export name result =
    let jobs = ref [] in
    let rec visit j =
      if not j.selected then (
        j.selected <- true;
        jobs := j :: !jobs;
        Stdlib.List.iter visit j.children) in
    visit result.job;
    let clear () = Stdlib.List.iter (fun j -> j.selected <- false) !jobs in
    clear ();
    Engine.thunk name (fun () ->
      check r;
      Fun.protect ~finally:clear (fun () ->
        Stdlib.List.iter (fun j ->
          j.selected <- true;
          if j.dirty then enqueue j) !jobs;
        settle r result)) () in
  let x = export left a in
  x, export right b

let group () = { state = !Engine.e; roots=[] }

let outside g =
  if g.state != !Engine.e || g.state.stack <> [] then
    invalid_arg "Standing: observation requires the original editor"

let register group read detach =
  outside group;
  let demand () = ignore (read ()) in
  (try demand () with exn -> detach (); raise exn);
  group.roots <- demand :: group.roots;
  {group; read; demand; detach; live=true}

(* A terminal observer has no outward DCG edge. Without imports, every
   wake-up comes from set and is already in the region queue. *)
let observe_local group result =
  outside group;
  let r = result.job.region in
  if r.sources <> [] then invalid_arg "Standing.observe_local: imported source";
  seal result;
  r.boundary <- Local;
  let read () =
    check r;
    if r.high < 0 && r.used = 0 then cached result else settle r result in
  register group read ignore

(* Fuse the export into each ordinary reader. Each gets its own clock
   edge. A single put signals all readers, including those that wait
   across several intervening stabilizations. *)
let observe_reader group result =
  let observer = observe_local group result in
  let r = result.job.region in
  let read () =
    check r;
    r.boundary <- Listening;
    if r.high < 0 && r.used = 0 then (
      ignore (Engine.get r.clock);
      cached result)
    else settle r result in
  read, observer

(* The named export is a second demand path. Its ordinary clock read
   arms one notification. Once signaled it cannot need another until
   its next evaluation, even if the editor settles the queue first. *)
let observe_export group ~name result =
  let observer = observe_local group result in
  let r = result.job.region in
  let root = Engine.thunk name (fun () ->
    r.boundary <- Listening;
    settle r result) () in
  root, observer

let observe group root = register group (fun () -> Engine.force root) ignore

let release obs =
  outside obs.group;
  if obs.live then (
    obs.live <- false;
    obs.detach ();
    obs.group.roots <- Stdlib.List.filter (fun f -> f != obs.demand) obs.group.roots)

let stabilize group =
  outside group;
  Stdlib.List.iter (fun demand -> demand ()) (Stdlib.List.rev group.roots)

let value obs =
  if not obs.live then invalid_arg "Standing: released observer";
  outside obs.group;
  obs.read ()

(* A destination-passing loop is already topologically ordered. Only
   the schedule is fixed. Keep every step's dynamic trace in Adapton. *)

end
module PriorMixed () = struct
  let r = Prior.create ~clock:(Symbol.text "clock")
  let group = Prior.group ()
  module Var = struct
    let create v = Prior.input r v
    let watch = Prior.watch
    let set = Prior.set
  end
  let const v = Var.watch (Var.create v)
  let map = Prior.map
  let map2 = Prior.map2
  let all = Prior.all
  let structural t = Prior.set_equal t (fun a b -> compare a b = 0); t
  let observe t = Prior.observe_export group ~name:(Symbol.text "result") t
  let stabilize () = Prior.stabilize group
  module Observer = struct let value_exn (_,obs) = Prior.value obs end
end

module PriorDirect () = struct
  let r = Prior.create ~clock:(Symbol.text "clock")
  let group = Prior.group ()
  module Var = struct
    let create v = Prior.input r v
    let watch = Prior.watch
    let set = Prior.set
  end
  let const v = Var.watch (Var.create v)
  let map = Prior.map
  let map2 = Prior.map2
  let all = Prior.all
  let structural t = Prior.set_equal t (fun a b -> compare a b = 0); t
  let observe t = Prior.observe_reader group t
  let stabilize () = Prior.stabilize group
  module Observer = struct let value_exn (_,obs) = Prior.value obs end
end

let via_priorpanel () =
 let module I = PriorDirect () in


  let inputs = Array.map (fun (a,b) -> I.Var.create (a,b,-1)) chunks in
  let env = Array.init width (fun _ -> I.const 0) in
  let leaves = Array.map (fun src ->
    let before = I.all (Array.to_list env) in
    let checked = I.map2 before (I.Var.watch src) ~f:(fun old input ->
      check (Array.get (Array.of_list old)) input) in
    Array.iteri (fun i prev ->
      env.(i) <- I.map2 prev checked ~f:(fun v (mask,u,_) ->
        if has mask i then u.(i) else v)) env;
    I.map checked ~f:(fun (_,_,r) -> Leaf r)) inputs in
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
  editor := (fun () -> I.Observer.value_exn root);
  let ordinary_panel = thunk (Symbol.text "panel") (fun () -> (fst root) ()) () in
  panel := (fun () -> force ordinary_panel);
  edit,ask,inspect

let via_prior () =
 let module I = PriorMixed () in


  let inputs = Array.map (fun (a,b) -> I.Var.create (a,b,-1)) chunks in
  let env = Array.init width (fun _ -> I.const 0) in
  let leaves = Array.map (fun src ->
    let before = I.all (Array.to_list env) in
    let checked = I.map2 before (I.Var.watch src) ~f:(fun old input ->
      check (Array.get (Array.of_list old)) input) in
    Array.iteri (fun i prev ->
      env.(i) <- I.map2 prev checked ~f:(fun v (mask,u,_) ->
        if has mask i then u.(i) else v)) env;
    I.map checked ~f:(fun (_,_,r) -> Leaf r)) inputs in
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
  editor := (fun () -> I.Observer.value_exn root);
  panel := !editor;
  edit,ask,inspect

module OldCount = struct
module Engine = Adapton
(* A region has a fixed set of exports. Static heights avoid dynamic cycle
   checks. The ordinary thunk owns the ordered trace of boundary reads. *)
type boundary = Export | Local | Listening

type region = {
  engine : Engine.engine;
  clock : int Engine.cell;
  mutable boundary : boundary;
  mutable epoch : int;
  mutable sealed : bool;
  mutable running : bool;
  mutable broken : bool;
  mutable buckets : job list array;
  mutable buffer : job array;
  mutable used : int;
  mutable dense : bool;
  mutable high : int;
  mutable ready : int array;
  mutable sources : job list;
  mutable count : int;
}
and job = {
  region : region;
  rank : int;
  children : job list;
  mutable parents : job list;
  mutable active : bool;
  mutable selected : bool;
  mutable dirty : bool;
  mutable queued : bool;
  mutable run : unit -> bool;
}

type 'a t = { job : job; mutable cached : 'a option; mutable equal : 'a -> 'a -> bool }
type 'a input = { src : 'a t; pending : 'a ref }
type group = { state : Engine.engine; mutable roots : (unit -> unit) list }
type 'a observer = {
  group : group; read : unit -> 'a; demand : unit -> unit;
  detach : unit -> unit; mutable live : bool
}

let check r = incr checks;
  if r.engine != !Engine.e || r.broken || r.running then
    invalid_arg "Standing: wrong engine, failed or reentrant region"

let editor r =
  check r;
  if r.engine.stack <> [] then invalid_arg "Standing: editor operation inside a thunk"

let create ~clock =
  let engine = !Engine.e in
  if engine.stack <> [] then invalid_arg "Standing.create inside a thunk";
  {engine; clock=Engine.cell clock 0; boundary=Export; epoch=0; sealed=false; running=false;
   broken=false; buckets=[||]; buffer=[||]; used=0; dense=true; high=(-1); ready=[||]; sources=[]; count=0}

(* One bit per height. Every parent has a strictly higher rank, so while
   draining we never need to revisit a completed word. Use 16 bits per
   word to keep every operation within the portable OCaml int range. *)
let capacity = 16

let init_buckets r height seed =
  r.buffer <- Array.make capacity seed;
  r.buckets <- Array.make (height+1) [];
  r.ready <- Array.make (1 + (height lsr 4)) 0

let mark r rank =
  let w = rank lsr 4 in
  r.ready.(w) <- r.ready.(w) lor (1 lsl (rank land 15))

let push_bucket r j =
  if r.buckets.(j.rank) = [] then mark r j.rank;
  r.buckets.(j.rank) <- j :: r.buckets.(j.rank);
  r.high <- max j.rank r.high

(* Descending height puts the next job at the end. New ties go after
   old ties, preserving the bucket queue's last-in-first-out order. *)
let rec insert buffer j i =
  if i > 0 && buffer.(i-1).rank < j.rank then (
    buffer.(i) <- buffer.(i-1);
    insert buffer j (i-1))
  else buffer.(i) <- j

let spill r j =
  r.dense <- true;
  for i=0 to r.used-1 do push_bucket r r.buffer.(i) done;
  r.used <- 0;
  push_bucket r j

let enqueue j =
  if j.active then j.dirty <- true;
  if j.active && j.selected && not j.queued then (
    let r = j.region in
    incr pushed; j.queued <- true;
    if r.dense then push_bucket r j
    else if r.used = capacity then spill r j
    else (
      insert r.buffer j r.used;
      r.used <- r.used+1))

let cached t = Option.get t.cached
let height t = t.job.rank
let evaluations r = r.count

let make region children compute =
  editor region;
  if region.sealed then invalid_arg "Standing: sealed region";
  let rank = Stdlib.List.fold_left (fun h j -> max h (j.rank+1)) 0 children in
  let job = {region; rank; children; parents=[]; active=false; selected=true; dirty=true; queued=false;
             run=(fun () -> false)} in
  let t = {job; cached=None; equal=(==)} in
  job.run <- (fun () ->
    job.dirty <- false;
    incr jobs; region.count <- region.count+1;
    let v = compute () in
    match t.cached with
    | Some old when (incr calls_eq; t.equal old v) -> false
    | _ -> incr changes; t.cached <- Some v; true);
  t

let set_equal x equal =
  let r = x.job.region in
  editor r;
  if r.sealed then invalid_arg "Standing.set_equal: sealed region";
  x.equal <- equal

let input r v =
  let pending = ref v in
  {pending; src=make r [] (fun () -> !pending)}
let watch x = x.src

let set x v =
  let j = x.src.job in
  let r = j.region in
  editor r;
  if !(x.pending) != v then (
    x.pending := v;
    if j.active then (
      enqueue j;
      r.epoch <- r.epoch + 1;
      if r.boundary <> Local then (
        incr signals; Engine.put r.clock r.epoch;
        if r.boundary = Listening then r.boundary <- Local)))

let import r read =
  let t = make r [] read in
  r.sources <- t.job :: r.sources;
  t

let map x ~f = make x.job.region [x.job] (fun () -> f (cached x))
let map2 x y ~f =
  if x.job.region != y.job.region then invalid_arg "Standing.map2: mixed regions";
  make x.job.region [x.job;y.job] (fun () -> f (cached x) (cached y))

let all = function
  | [] -> invalid_arg "Standing.all: empty"
  | x::_ as xs ->
      let r = x.job.region in
      let children = Stdlib.List.map (fun t ->
        if t.job.region != r then invalid_arg "Standing.all: mixed regions"; t.job) xs in
      make r children (fun () -> Stdlib.List.map cached xs)

let first_bit mask =
  let a = if mask land 255 = 0 then 8 else 0 in
  let b = if (mask lsr a) land 15 = 0 then a+4 else a in
  let c = if (mask lsr b) land 3 = 0 then b+2 else b in
  if (mask lsr c) land 1 = 0 then c+1 else c

(* At a fork no sibling can justify running a join above the next
   height. Stop after that single hop and queue its successors. This
   also bounds the call stack for nested forks. *)
let rec fan_out limit = function
  | [] -> ()
  | p :: rest ->
      (if p.selected && not p.queued &&
          (p.rank <= limit || (match p.children with [_] -> true | _ -> false))
       then (
         if p.run () then Stdlib.List.iter enqueue p.parents)
       else enqueue p);
      fan_out limit rest

(* A sole parent can inherit the original frontier. Taking a unary
   shortcut does not make another input to a later join ready. *)
let rec propagate limit j =
  if j.run () then
    match j.parents with
    | [p] when p.selected && not p.queued &&
        (p.rank <= limit || (match p.children with [_] -> true | _ -> false)) ->
        propagate limit p
    | [] -> ()
    | [p] -> enqueue p
    | parents -> fan_out (min limit (j.rank+1)) parents

let rec run_bucket r rank = function
  | [] -> ()
  | j :: rest ->
      j.queued <- false;
      let limit =
        if rest <> [] then -1
        else if r.high < 0 then max_int
        else rank + 1 in
      propagate limit j;
      run_bucket r rank rest

let drain_buckets r =
  let word = ref 0 in
  while !word lsl 4 <= r.high do
    let bits = r.ready.(!word) in
    if bits = 0 then incr word else (
      let i = (!word lsl 4) + first_bit bits in
      r.ready.(!word) <- bits land (bits-1);
      let jobs = r.buckets.(i) in
      r.buckets.(i) <- [];
      if i = r.high then r.high <- -1;
      run_bucket r i jobs)
  done;
  r.high <- -1

(* Opening goes straight to buckets. Later batches start small. A
   spill, even during propagation, moves all remaining work to buckets
   until the current drain finishes. Stale slots only reference jobs
   already retained by the fixed graph. *)
let drain r =
  while r.used > 0 do
    let i = r.used-1 in
    let j = r.buffer.(i) in
    r.used <- i;
    j.queued <- false;
    let limit =
      if i=0 then max_int
      else if r.buffer.(i-1).rank = j.rank then -1
      else j.rank+1 in
    propagate limit j
  done;
  if r.dense then (
    drain_buckets r;
    r.dense <- false)

let settle r result =
  check r;
  r.running <- true;
  try
    if r.boundary <> Local then ignore (Engine.get r.clock);
    (* Refresh every imported observation to rebuild this thunk's trace.
       Owned inputs are queued directly by set. *)
    Stdlib.List.iter enqueue r.sources;
    incr drains; drain r;
    r.running <- false;
    cached result
  with exn ->
    r.running <- false; r.broken <- true; raise exn

(* Register each parent once, even when map2 or all repeats a child.
   Finish recursion before linking so any earlier link for this parent
   is still at the head of that child's list. *)
let link j =
  Stdlib.List.iter (fun child ->
    match child.parents with
    | p :: _ when p == j -> ()
    | _ -> child.parents <- j :: child.parents) j.children

let seal result =
  let r = result.job.region in
  editor r;
  if r.sealed then invalid_arg "Standing: already exported";
  r.sealed <- true;
  init_buckets r (height result) result.job;
  let rec activate j =
    if not j.active then (
      j.active <- true;
      Stdlib.List.iter activate j.children;
      link j;
      enqueue j) in
  activate result.job;
  r.sources <- Stdlib.List.rev (Stdlib.List.filter (fun j -> j.active) r.sources)

let thunk ~name result =
  let r = result.job.region in
  seal result;
  Engine.thunk name (fun () -> settle r result) ()

(* Each ordinary export needs its own read trace. Retain the union of
   both dependency sets, but only schedule work for the current force. *)
let pair ~left ~right a b =
  let r = a.job.region in
  editor r;
  if b.job.region != r || r.sealed || Symbol.equal left right then
    invalid_arg "Standing.pair: mixed regions, sealed region or duplicate name";
  r.sealed <- true;
  init_buckets r (max (height a) (height b)) a.job;
  let rec wire j =
    if not j.active then (
      j.active <- true;
      j.selected <- false;
      Stdlib.List.iter wire j.children;
      link j) in
  wire a.job;
  wire b.job;
  r.sources <- Stdlib.List.rev (Stdlib.List.filter (fun j -> j.active) r.sources);
  let export name result =
    let jobs = ref [] in
    let rec visit j =
      if not j.selected then (
        j.selected <- true;
        jobs := j :: !jobs;
        Stdlib.List.iter visit j.children) in
    visit result.job;
    let clear () = Stdlib.List.iter (fun j -> j.selected <- false) !jobs in
    clear ();
    Engine.thunk name (fun () ->
      check r;
      Fun.protect ~finally:clear (fun () ->
        Stdlib.List.iter (fun j ->
          j.selected <- true;
          if j.dirty then enqueue j) !jobs;
        settle r result)) () in
  let x = export left a in
  x, export right b

let group () = { state = !Engine.e; roots=[] }

let outside g = incr outside_calls;
  if g.state != !Engine.e || g.state.stack <> [] then
    invalid_arg "Standing: observation requires the original editor"

let register group read detach =
  outside group;
  let demand () = ignore (read ()) in
  (try demand () with exn -> detach (); raise exn);
  group.roots <- demand :: group.roots;
  {group; read; demand; detach; live=true}

(* A terminal observer has no outward DCG edge. Without imports, every
   wake-up comes from set and is already in the region queue. *)
let observe_local group result =
  outside group;
  let r = result.job.region in
  if r.sources <> [] then invalid_arg "Standing.observe_local: imported source";
  seal result;
  r.boundary <- Local;
  let read () =
    check r;
    if r.high < 0 && r.used = 0 then cached result else settle r result in
  register group read ignore

(* Fuse the export into each ordinary reader. Each gets its own clock
   edge. A single put signals all readers, including those that wait
   across several intervening stabilizations. *)
let observe_reader group result =
  let observer = observe_local group result in
  let r = result.job.region in
  let read () =
    incr panels; check r;
    r.boundary <- Listening;
    if r.high < 0 && r.used = 0 then (
      ignore (Engine.get r.clock);
      cached result)
    else settle r result in
  read, observer

(* The named export is a second demand path. Its ordinary clock read
   arms one notification. Once signaled it cannot need another until
   its next evaluation, even if the editor settles the queue first. *)
let observe_export group ~name result =
  let observer = observe_local group result in
  let r = result.job.region in
  let root = Engine.thunk name (fun () ->
    r.boundary <- Listening;
    settle r result) () in
  root, observer

let observe group root = register group (fun () -> Engine.force root) ignore

let release obs =
  outside obs.group;
  if obs.live then (
    obs.live <- false;
    obs.detach ();
    obs.group.roots <- Stdlib.List.filter (fun f -> f != obs.demand) obs.group.roots)

let stabilize group = incr batches;
  outside group;
  Stdlib.List.iter (fun demand -> demand ()) ((incr reversals; Stdlib.List.rev group.roots))

let value obs = incr reads;
  if not obs.live then invalid_arg "Standing: released observer";
  outside obs.group;
  obs.read ()

(* A destination-passing loop is already topologically ordered. Only
   the schedule is fixed. Keep every step's dynamic trace in Adapton. *)

end
module OldCountMixed () = struct
  let r = OldCount.create ~clock:(Symbol.text "clock")
  let group = OldCount.group ()
  module Var = struct
    let create v = OldCount.input r v
    let watch = OldCount.watch
    let set = OldCount.set
  end
  let const v = Var.watch (Var.create v)
  let map = OldCount.map
  let map2 = OldCount.map2
  let all = OldCount.all
  let structural t = OldCount.set_equal t (fun a b -> compare a b = 0); t
  let observe t = OldCount.observe_export group ~name:(Symbol.text "result") t
  let stabilize () = OldCount.stabilize group
  module Observer = struct let value_exn (_,obs) = OldCount.value obs end
end

module OldCountDirect () = struct
  let r = OldCount.create ~clock:(Symbol.text "clock")
  let group = OldCount.group ()
  module Var = struct
    let create v = OldCount.input r v
    let watch = OldCount.watch
    let set = OldCount.set
  end
  let const v = Var.watch (Var.create v)
  let map = OldCount.map
  let map2 = OldCount.map2
  let all = OldCount.all
  let structural t = OldCount.set_equal t (fun a b -> compare a b = 0); t
  let observe t = OldCount.observe_reader group t
  let stabilize () = OldCount.stabilize group
  module Observer = struct let value_exn (_,obs) = OldCount.value obs end
end

let via_oldpanel () =
 let module I = OldCountDirect () in


  let inputs = Array.map (fun (a,b) -> I.Var.create (a,b,-1)) chunks in
  let env = Array.init width (fun _ -> I.const 0) in
  let leaves = Array.map (fun src ->
    let before = I.all (Array.to_list env) in
    let checked = I.map2 before (I.Var.watch src) ~f:(fun old input ->
      check (Array.get (Array.of_list old)) input) in
    Array.iteri (fun i prev ->
      env.(i) <- I.map2 prev checked ~f:(fun v (mask,u,_) ->
        if has mask i then u.(i) else v)) env;
    I.map checked ~f:(fun (_,_,r) -> Leaf r)) inputs in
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
  editor := (fun () -> I.Observer.value_exn root);
  let ordinary_panel = thunk (Symbol.text "panel") (fun () -> (fst root) ()) () in
  panel := (fun () -> force ordinary_panel);
  edit,ask,inspect

let via_oldcount () =
 let module I = OldCountMixed () in


  let inputs = Array.map (fun (a,b) -> I.Var.create (a,b,-1)) chunks in
  let env = Array.init width (fun _ -> I.const 0) in
  let leaves = Array.map (fun src ->
    let before = I.all (Array.to_list env) in
    let checked = I.map2 before (I.Var.watch src) ~f:(fun old input ->
      check (Array.get (Array.of_list old)) input) in
    Array.iteri (fun i prev ->
      env.(i) <- I.map2 prev checked ~f:(fun v (mask,u,_) ->
        if has mask i then u.(i) else v)) env;
    I.map checked ~f:(fun (_,_,r) -> Leaf r)) inputs in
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
  editor := (fun () -> I.Observer.value_exn root);
  panel := !editor;
  edit,ask,inspect

module NewCount = struct
module Engine = Adapton
(* A region has a fixed set of exports. Static heights avoid dynamic cycle
   checks. The ordinary thunk owns the ordered trace of boundary reads. *)
type boundary = Export | Local | Listening

type region = {
  engine : Engine.engine;
  clock : int Engine.cell;
  mutable boundary : boundary;
  mutable epoch : int;
  mutable sealed : bool;
  mutable running : bool;
  mutable broken : bool;
  mutable buckets : job list array;
  mutable buffer : job array;
  mutable used : int;
  mutable dense : bool;
  mutable high : int;
  mutable ready : int array;
  mutable sources : job list;
  mutable count : int;
}
and job = {
  region : region;
  rank : int;
  children : job list;
  mutable parents : job list;
  mutable active : bool;
  mutable selected : bool;
  mutable dirty : bool;
  mutable queued : bool;
  mutable run : unit -> bool;
}

type 'a t = { job : job; mutable cached : 'a option; mutable equal : ('a -> 'a -> bool) option }
type 'a input = { src : 'a t; pending : 'a ref }
type group = { state : Engine.engine; mutable roots : (unit -> unit) list }
type 'a observer = {
  group : group; read : unit -> 'a; demand : unit -> unit;
  detach : unit -> unit; mutable live : bool
}

let check r = incr checks;
  if r.engine != !Engine.e || r.broken || r.running then
    invalid_arg "Standing: wrong engine, failed or reentrant region"

let editor r =
  check r;
  if r.engine.stack <> [] then invalid_arg "Standing: editor operation inside a thunk"

let create ~clock =
  let engine = !Engine.e in
  if engine.stack <> [] then invalid_arg "Standing.create inside a thunk";
  {engine; clock=Engine.cell clock 0; boundary=Export; epoch=0; sealed=false; running=false;
   broken=false; buckets=[||]; buffer=[||]; used=0; dense=true; high=(-1); ready=[||]; sources=[]; count=0}

(* One bit per height. Every parent has a strictly higher rank, so while
   draining we never need to revisit a completed word. Use 16 bits per
   word to keep every operation within the portable OCaml int range. *)
let capacity = 16

let init_buckets r height seed =
  r.buffer <- Array.make capacity seed;
  r.buckets <- Array.make (height+1) [];
  r.ready <- Array.make (1 + (height lsr 4)) 0

let mark r rank =
  let w = rank lsr 4 in
  r.ready.(w) <- r.ready.(w) lor (1 lsl (rank land 15))

let push_bucket r j =
  if r.buckets.(j.rank) = [] then mark r j.rank;
  r.buckets.(j.rank) <- j :: r.buckets.(j.rank);
  r.high <- max j.rank r.high

(* Descending height puts the next job at the end. New ties go after
   old ties, preserving the bucket queue's last-in-first-out order. *)
let rec insert buffer j i =
  if i > 0 && buffer.(i-1).rank < j.rank then (
    buffer.(i) <- buffer.(i-1);
    insert buffer j (i-1))
  else buffer.(i) <- j

let spill r j =
  r.dense <- true;
  for i=0 to r.used-1 do push_bucket r r.buffer.(i) done;
  r.used <- 0;
  push_bucket r j

let enqueue j =
  if j.active then j.dirty <- true;
  if j.active && j.selected && not j.queued then (
    let r = j.region in
    incr pushed; j.queued <- true;
    if r.dense then push_bucket r j
    else if r.used = capacity then spill r j
    else (
      insert r.buffer j r.used;
      r.used <- r.used+1))

let cached t = Option.get t.cached
let height t = t.job.rank
let evaluations r = r.count

let make region children compute =
  editor region;
  if region.sealed then invalid_arg "Standing: sealed region";
  let rank = Stdlib.List.fold_left (fun h j -> max h (j.rank+1)) 0 children in
  let job = {region; rank; children; parents=[]; active=false; selected=true; dirty=true; queued=false;
             run=(fun () -> false)} in
  let t = {job; cached=None; equal=None} in
  job.run <- (fun () ->
    job.dirty <- false;
    incr jobs; region.count <- region.count+1;
    let v = compute () in
    match t.cached with
    | Some old when (match t.equal with None -> old == v | Some eq -> incr calls_eq; eq old v) -> false
    | _ -> incr changes; t.cached <- Some v; true);
  t

let set_equal x equal =
  let r = x.job.region in
  editor r;
  if r.sealed then invalid_arg "Standing.set_equal: sealed region";
  x.equal <- Some equal

let input r v =
  let pending = ref v in
  {pending; src=make r [] (fun () -> !pending)}
let watch x = x.src

let set x v =
  let j = x.src.job in
  let r = j.region in
  editor r;
  if !(x.pending) != v then (
    x.pending := v;
    if j.active then (
      enqueue j;
      r.epoch <- r.epoch + 1;
      if r.boundary <> Local then (
        incr signals; Engine.put r.clock r.epoch;
        if r.boundary = Listening then r.boundary <- Local)))

let import r read =
  let t = make r [] read in
  r.sources <- t.job :: r.sources;
  t

let map x ~f = make x.job.region [x.job] (fun () -> f (cached x))
let map2 x y ~f =
  if x.job.region != y.job.region then invalid_arg "Standing.map2: mixed regions";
  make x.job.region [x.job;y.job] (fun () -> f (cached x) (cached y))

let all = function
  | [] -> invalid_arg "Standing.all: empty"
  | x::_ as xs ->
      let r = x.job.region in
      let children = Stdlib.List.map (fun t ->
        if t.job.region != r then invalid_arg "Standing.all: mixed regions"; t.job) xs in
      make r children (fun () -> Stdlib.List.map cached xs)

let first_bit mask =
  let a = if mask land 255 = 0 then 8 else 0 in
  let b = if (mask lsr a) land 15 = 0 then a+4 else a in
  let c = if (mask lsr b) land 3 = 0 then b+2 else b in
  if (mask lsr c) land 1 = 0 then c+1 else c

(* At a fork no sibling can justify running a join above the next
   height. Stop after that single hop and queue its successors. This
   also bounds the call stack for nested forks. *)
let rec fan_out limit = function
  | [] -> ()
  | p :: rest ->
      (if p.selected && not p.queued &&
          (p.rank <= limit || (match p.children with [_] -> true | _ -> false))
       then (
         if p.run () then Stdlib.List.iter enqueue p.parents)
       else enqueue p);
      fan_out limit rest

(* A sole parent can inherit the original frontier. Taking a unary
   shortcut does not make another input to a later join ready. *)
let rec propagate limit j =
  if j.run () then
    match j.parents with
    | [p] when p.selected && not p.queued &&
        (p.rank <= limit || (match p.children with [_] -> true | _ -> false)) ->
        propagate limit p
    | [] -> ()
    | [p] -> enqueue p
    | parents -> fan_out (min limit (j.rank+1)) parents

let rec run_bucket r rank = function
  | [] -> ()
  | j :: rest ->
      j.queued <- false;
      let limit =
        if rest <> [] then -1
        else if r.high < 0 then max_int
        else rank + 1 in
      propagate limit j;
      run_bucket r rank rest

let drain_buckets r =
  let word = ref 0 in
  while !word lsl 4 <= r.high do
    let bits = r.ready.(!word) in
    if bits = 0 then incr word else (
      let i = (!word lsl 4) + first_bit bits in
      r.ready.(!word) <- bits land (bits-1);
      let jobs = r.buckets.(i) in
      r.buckets.(i) <- [];
      if i = r.high then r.high <- -1;
      run_bucket r i jobs)
  done;
  r.high <- -1

(* Opening goes straight to buckets. Later batches start small. A
   spill, even during propagation, moves all remaining work to buckets
   until the current drain finishes. Stale slots only reference jobs
   already retained by the fixed graph. *)
let drain r =
  while r.used > 0 do
    let i = r.used-1 in
    let j = r.buffer.(i) in
    r.used <- i;
    j.queued <- false;
    let limit =
      if i=0 then max_int
      else if r.buffer.(i-1).rank = j.rank then -1
      else j.rank+1 in
    propagate limit j
  done;
  if r.dense then (
    drain_buckets r;
    r.dense <- false)

let settle_checked r result =
  r.running <- true;
  try
    if r.boundary <> Local then ignore (Engine.get r.clock);
    (* Refresh every imported observation to rebuild this thunk's trace.
       Owned inputs are queued directly by set. *)
    Stdlib.List.iter enqueue r.sources;
    incr drains; drain r;
    r.running <- false;
    cached result
  with exn ->
    r.running <- false; r.broken <- true; raise exn

let settle r result =
  check r;
  settle_checked r result

(* Register each parent once, even when map2 or all repeats a child.
   Finish recursion before linking so any earlier link for this parent
   is still at the head of that child's list. *)
let link j =
  Stdlib.List.iter (fun child ->
    match child.parents with
    | p :: _ when p == j -> ()
    | _ -> child.parents <- j :: child.parents) j.children

let seal result =
  let r = result.job.region in
  editor r;
  if r.sealed then invalid_arg "Standing: already exported";
  r.sealed <- true;
  init_buckets r (height result) result.job;
  let rec activate j =
    if not j.active then (
      j.active <- true;
      Stdlib.List.iter activate j.children;
      link j;
      enqueue j) in
  activate result.job;
  r.sources <- Stdlib.List.rev (Stdlib.List.filter (fun j -> j.active) r.sources)

let thunk ~name result =
  let r = result.job.region in
  seal result;
  Engine.thunk name (fun () -> settle r result) ()

(* Each ordinary export needs its own read trace. Retain the union of
   both dependency sets, but only schedule work for the current force. *)
let pair ~left ~right a b =
  let r = a.job.region in
  editor r;
  if b.job.region != r || r.sealed || Symbol.equal left right then
    invalid_arg "Standing.pair: mixed regions, sealed region or duplicate name";
  r.sealed <- true;
  init_buckets r (max (height a) (height b)) a.job;
  let rec wire j =
    if not j.active then (
      j.active <- true;
      j.selected <- false;
      Stdlib.List.iter wire j.children;
      link j) in
  wire a.job;
  wire b.job;
  r.sources <- Stdlib.List.rev (Stdlib.List.filter (fun j -> j.active) r.sources);
  let export name result =
    let jobs = ref [] in
    let rec visit j =
      if not j.selected then (
        j.selected <- true;
        jobs := j :: !jobs;
        Stdlib.List.iter visit j.children) in
    visit result.job;
    let clear () = Stdlib.List.iter (fun j -> j.selected <- false) !jobs in
    clear ();
    Engine.thunk name (fun () ->
      check r;
      Fun.protect ~finally:clear (fun () ->
        Stdlib.List.iter (fun j ->
          j.selected <- true;
          if j.dirty then enqueue j) !jobs;
        settle r result)) () in
  let x = export left a in
  x, export right b

let group () = { state = !Engine.e; roots=[] }

let outside g = incr outside_calls;
  if g.state != !Engine.e || g.state.stack <> [] then
    invalid_arg "Standing: observation requires the original editor"

let register group read detach =
  outside group;
  let demand () = ignore (read ()) in
  (try demand () with exn -> detach (); raise exn);
  group.roots <- demand :: group.roots;
  {group; read; demand; detach; live=true}

(* A terminal observer has no outward DCG edge. Without imports, every
   wake-up comes from set and is already in the region queue. *)
let observe_local group result =
  outside group;
  let r = result.job.region in
  if r.sources <> [] then invalid_arg "Standing.observe_local: imported source";
  seal result;
  r.boundary <- Local;
  let read () =
    check r;
    if r.high < 0 && r.used = 0 then cached result else settle_checked r result in
  register group read ignore

(* Fuse the export into each ordinary reader. Each gets its own clock
   edge. A single put signals all readers, including those that wait
   across several intervening stabilizations. *)
let observe_reader group result =
  let observer = observe_local group result in
  let r = result.job.region in
  let read () =
    incr panels; check r;
    r.boundary <- Listening;
    if r.high < 0 && r.used = 0 then (
      ignore (Engine.get r.clock);
      cached result)
    else settle_checked r result in
  read, observer

(* The named export is a second demand path. Its ordinary clock read
   arms one notification. Once signaled it cannot need another until
   its next evaluation, even if the editor settles the queue first. *)
let observe_export group ~name result =
  let observer = observe_local group result in
  let r = result.job.region in
  let root = Engine.thunk name (fun () ->
    r.boundary <- Listening;
    settle r result) () in
  root, observer

let observe group root = register group (fun () -> Engine.force root) ignore

let release obs =
  outside obs.group;
  if obs.live then (
    obs.live <- false;
    obs.detach ();
    obs.group.roots <- Stdlib.List.filter (fun f -> f != obs.demand) obs.group.roots)

let stabilize group = incr batches;
  outside group;
  match group.roots with
  | [] -> ()
  | [demand] -> demand ()
  | roots -> Stdlib.List.iter (fun demand -> demand ()) (Stdlib.List.rev roots)

let value obs = incr reads;
  if not obs.live then invalid_arg "Standing: released observer";
  outside obs.group;
  obs.read ()

(* A destination-passing loop is already topologically ordered. Only
   the schedule is fixed. Keep every step's dynamic trace in Adapton. *)

end
module NewCountMixed () = struct
  let r = NewCount.create ~clock:(Symbol.text "clock")
  let group = NewCount.group ()
  module Var = struct
    let create v = NewCount.input r v
    let watch = NewCount.watch
    let set = NewCount.set
  end
  let const v = Var.watch (Var.create v)
  let map = NewCount.map
  let map2 = NewCount.map2
  let all = NewCount.all
  let structural t = NewCount.set_equal t (fun a b -> compare a b = 0); t
  let observe t = NewCount.observe_export group ~name:(Symbol.text "result") t
  let stabilize () = NewCount.stabilize group
  module Observer = struct let value_exn (_,obs) = NewCount.value obs end
end

module NewCountDirect () = struct
  let r = NewCount.create ~clock:(Symbol.text "clock")
  let group = NewCount.group ()
  module Var = struct
    let create v = NewCount.input r v
    let watch = NewCount.watch
    let set = NewCount.set
  end
  let const v = Var.watch (Var.create v)
  let map = NewCount.map
  let map2 = NewCount.map2
  let all = NewCount.all
  let structural t = NewCount.set_equal t (fun a b -> compare a b = 0); t
  let observe t = NewCount.observe_reader group t
  let stabilize () = NewCount.stabilize group
  module Observer = struct let value_exn (_,obs) = NewCount.value obs end
end

let via_newpanel () =
 let module I = NewCountDirect () in


  let inputs = Array.map (fun (a,b) -> I.Var.create (a,b,-1)) chunks in
  let env = Array.init width (fun _ -> I.const 0) in
  let leaves = Array.map (fun src ->
    let before = I.all (Array.to_list env) in
    let checked = I.map2 before (I.Var.watch src) ~f:(fun old input ->
      check (Array.get (Array.of_list old)) input) in
    Array.iteri (fun i prev ->
      env.(i) <- I.map2 prev checked ~f:(fun v (mask,u,_) ->
        if has mask i then u.(i) else v)) env;
    I.map checked ~f:(fun (_,_,r) -> Leaf r)) inputs in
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
  editor := (fun () -> I.Observer.value_exn root);
  let ordinary_panel = thunk (Symbol.text "panel") (fun () -> (fst root) ()) () in
  panel := (fun () -> force ordinary_panel);
  edit,ask,inspect

let via_newcount () =
 let module I = NewCountMixed () in


  let inputs = Array.map (fun (a,b) -> I.Var.create (a,b,-1)) chunks in
  let env = Array.init width (fun _ -> I.const 0) in
  let leaves = Array.map (fun src ->
    let before = I.all (Array.to_list env) in
    let checked = I.map2 before (I.Var.watch src) ~f:(fun old input ->
      check (Array.get (Array.of_list old)) input) in
    Array.iteri (fun i prev ->
      env.(i) <- I.map2 prev checked ~f:(fun v (mask,u,_) ->
        if has mask i then u.(i) else v)) env;
    I.map checked ~f:(fun (_,_,r) -> Leaf r)) inputs in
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
  editor := (fun () -> I.Observer.value_exn root);
  panel := !editor;
  edit,ask,inspect

let ()=
 assert (Stdlib.List.mem ordinary ["batch";"hybrid";"indexed";"general";"bespoke";"fresh";"peer";"fixed";"standing";"export";"direct";"local";"prior";"priorpanel";"oldcount";"oldpanel";"newcount";"newpanel"]);
 assert (Stdlib.List.mem mode ["check";"time"]);
 set_mode(Timing);
 Gc.full_major();
 let times=Array.make 3201 0. in
 let t=now() in
 let edit,ask,inspect=
  if ordinary="hybrid" then indexed true else
  if ordinary="batch" then indexed false else
  if ordinary="indexed" then indexed_jsi () else match ordinary with
 | "peer"->peer() | "fixed"->fixed() | "standing"->standing() | "export"->via_export() | "direct"->via_direct() | "local"->via_local() | "prior"->via_prior() | "priorpanel"->via_priorpanel() | "oldcount"->via_oldcount() | "oldpanel"->via_oldpanel() | "newcount"->via_newcount() | "newpanel"->via_newpanel()
 | "fresh"->fresh()
 | "general"->incremental (Hash_trie.empty ~name:(name "context" (-1)) ~depth:1) (step lookup general)
 | "bespoke"->incremental (Array.map(fun key->cell(Symbol.call(name "export" (-1))key)0)keys) (step read direct)
 | _->assert false in
 Array.iteri(fun i _->
  if i=129 && mode="check" then start_counts:=counts ();
  let line=edits.((max 0 (i-1)/2) mod 64) in let omit=if i mod 2=1 then line else -1 in
  if i>0 then edit owner.(line) omit;
  ask();
  if period>0 && i mod period=0 then (
    let j = owner.(line) in
    let answer = match !point with
      | None ->
        let t = !panel () in
        if mode="check" then assert(t = !editor ());
        t
      | Some (get, read) ->
        let t = read j in
        if mode="check" then assert(t = get j);
        t in
    checksum := !checksum + count answer 0 m owner.(line));
  if mode="check" then (calls:=(-1):: !visited @ !calls; visited:=[]);times.(i)<-1e6*.(now()-.t);
  if mode="check" && i<=128 then verify omit (inspect());
 )times; samples := times
let encode (key,op) = key*3+op

let emit = publish
let publish s = emit (string_of_int !checksum ^ ":" ^ s)
let () =
  let ints a = String.concat "," (Array.to_list (Array.map string_of_int a)) in
  if mode="check" then publish (ints (Array.map encode program)^";"^ints starts^";"^ints edits^"#"^ints (Array.of_list (Stdlib.List.map2 (-) (counts ()) !start_counts)))
  else publish (String.concat " " (Array.to_list (Array.map (Printf.sprintf "%.0f") !samples)))
