open Engine
let n = int_of_string Sys.argv.(1)
let shape = Sys.argv.(2)
let seed = int_of_string Sys.argv.(3)
let k = int_of_string Sys.argv.(4)
let mode = Sys.argv.(5)
let kind=Sys.argv.(6)
let sites=kind="sites"
let reverse=kind<>"forward"
let index_of u=if reverse then n-1-u else u
let inc = k > 0
let split = Array.length Sys.argv > 7 && Sys.argv.(7)="split"
let () = if split then assert (sites && shape="ring" && inc)
let rng = Random.State.make [|seed|]
let draw m = Random.State.int rng m
let raw = ref []
let choices = ref []
let edge ?(edit=false) u v =
  raw := (u,v) :: !raw;
  if edit then choices := (u,v) :: !choices
let ring start len edit =
  for i=0 to len-1 do edge ~edit (start+i) (start+(i+1) mod len) done
let () =
  match shape with
  | "head" | "tail" ->
    for i=0 to n-2 do
      edge ~edit:(if shape="head" then i<n/8 else i>=n-1-n/8) i (i+1)
    done
  | "last" | "arm" | "shortcut" ->
    for t=0 to n/4-1 do
      let i=t*4 in
      edge ~edit:(shape="arm") i (i+1); edge i (i+2);
      edge (i+1) (i+3); edge (i+2) (i+3);
      edge ~edit:(shape<>"arm") i (i+3);
      if i+4<n then edge (i+3) (i+4)
    done
  | "rings" -> for t=0 to n/16-1 do ring (16*t) 16 true done
  | "ring" -> ring 0 n true
  | "bridge" | "spare" ->
    (* 32 independent pairs of equal rings. *)
    let size=n/64 in
    for i=0 to 31 do
      let a=i*2*size in
      ring a size false; ring (a+size) size false;
      edge ~edit:true a (a+size);
      if shape="spare" then edge (a+1) (a+size+1)
    done
  | _ -> invalid_arg shape
let choices = Array.of_list !choices
let () = for i=0 to 31 do
  let j=i+draw(Array.length choices-i) in
  let tmp=choices.(i) in choices.(i)<-choices.(j); choices.(j)<-tmp
 done
let edits=Array.init 32 (fun i ->
 if shape="last" then (let u,_=choices.(i/3) in u,u+3-i mod 3)
 else choices.(i))
let ()=assert(List.length(List.sort_uniq compare (Array.to_list edits))=32)
let bit=Hashtbl.create 32
let ()=Array.iteri(fun i e -> Hashtbl.add bit e (1 lsl i))edits
let input=List.map(fun ((u,v) as e)->u,v,Option.value ~default:0 (Hashtbl.find_opt bit e))!raw
let graph=ref [||]
let prepare ()=
 graph:=Array.make n [];
 List.iter(fun (u,v,b)->
   let a,z=if reverse then index_of v,index_of u else u,v in
   !graph.(a)<-(z,b):: !graph.(a))input
let words = ((if sites then n/16 else n)+61)/62
let add bits v =
  bits.(v/62) <- bits.(v/62) lor (1 lsl (v mod 62))
let union dst src =
  for i=0 to words-1 do dst.(i) <- dst.(i) lor src.(i) done
let visited = ref 0
(* Tarjan pops sinks first. Successor rows are ready when a component closes.
   A singleton gets its own bit only via a self-loop. *)
let solve index_of low high disabled outside =
  (* count vertices *)
  let size = high-low in
  let index = Array.make size (-1) and link = Array.make size 0 in
  let rows = Array.make size [||] and stack = Array.make size 0 in
  let top = ref 0 and next = ref 0 in
  let rec visit u =
    let i=u-low in
    index.(i) <- !next; link.(i) <- !next; incr next;
    stack.(!top) <- u; incr top;
    List.iter (fun (v,mask) ->
      if (mask land disabled=0) && v<high then (
        let j=v-low in
        if index.(j)<0 then (visit v; link.(i) <- min link.(i) link.(j))
        else if Array.length rows.(j)=0 then link.(i) <- min link.(i) index.(j)
      )) !graph.(u);
    if link.(i)=index.(i) then (
      let bits=Array.make words 0 and stop= !top in
      decr top;
      while stack.(!top)<>u do decr top done;
      for p= !top to stop-1 do rows.(stack.(p)-low) <- bits done;
      for p= !top to stop-1 do
        let a=stack.(p) in
        if sites && index_of a mod 16=0 then add bits (index_of a/16);
        List.iter (fun (b,mask) ->
          if disabled land mask=0 then (
            let other=if b>=high then outside b else rows.(b-low) in
            if bits != other then union bits other;
            if not sites then add bits (index_of b)
          )) !graph.(a)
      done)
  in
  for u=low to high-1 do if index.(u-low)<0 then visit u done;
  rows
type tree = Leaf of int * int array array | Branch of tree * tree
let plain () =
  let omit = ref 0 in
  (fun i -> omit:= !omit lor (1 lsl i)), (fun () -> Leaf(0,solve index_of 0 n !omit (fun _ -> assert false))),1,n
let incremental index_of =
  (* forbid cuts inside the span of any backward edge *)
  let end_at = Array.init n Fun.id in
  Array.iteri (fun u -> List.iter (fun (v,_) -> end_at.(v) <- max u end_at.(v))) !graph;
  let pending=ref (-1) and until=ref 0 and cuts=ref [0,0] in
  for i=0 to n-2 do
    until := max !until end_at.(i);
    pending := max !pending (Symbol.whole_level (Symbol.nat (i+1)));
    if i>= !until then (
      if !pending>=k then cuts:=(i+1,!pending):: !cuts;
      pending:= -1)
  done;
  let bounds=Array.of_list (List.rev ((n,0):: !cuts)) in
  let m=Array.length bounds-1 in
  let pos i=fst bounds.(i) in
  let owner=Array.make n 0 and longest=ref 0 in
  for i=0 to m-1 do
    let len=pos(i+1)-pos i in
    Array.fill owner (pos i) len i; longest:=max len !longest
  done;
  let name i s=Symbol.tag (Symbol.nat (pos i)) s in
  let input=Array.init m (fun i -> cell (name i "edit") 0) in
  let outputs=Array.init m (fun i -> thunk_at (name i "rows")) in
  let block i =
    let read v =
      let j=owner.(v) in
      (force outputs.(j)).(v-pos j) in
    solve index_of (pos i) (pos(i+1)) (get input.(i)) read in
  Array.iteri (fun i _ -> ignore(thunk (name i "rows") block i)) outputs;
  let rec demand (l,h) =
    if h=l+1 then Leaf(pos l,force outputs.(l))
    else (
      let at=ref (l+1) in
      for j=l+2 to h-1 do
        if snd bounds.(j)>snd bounds.(!at) then at:=j
      done;
      let child a b = memo (Symbol.text (Printf.sprintf "range-%d-%d" (pos a) (pos b))) demand (a,b) in
      let right=child !at h in
      Branch(child l !at,right)) in
  let root=thunk (Symbol.text "closure") demand (0,m) in
  let masks=Array.make m 0 in
  let submit i =
    let u,v=edits.(i) in
    let j=owner.(if reverse then index_of v else u) in
    masks.(j)<-masks.(j) lor (1 lsl i);
    put input.(j) masks.(j) in
  submit,(fun () -> force root),m,!longest
(* In reverse order the deleted u -> v copy was a dependency v -> u.
   Start the new order at u, so all remaining dependencies point forward.
   The rotation is its own inverse in original variable coordinates. *)
let open_ring () =
  let u,v=edits.(0) in
  let rotated x=(u-x+n) mod n in
  let next=Array.make n [] in
  List.iter (fun (src,dst,b) ->
    if (src,dst)<>(u,v) then (
      let a=rotated dst and z=rotated src in
      assert (a<z);
      next.(a)<-(z,b)::next.(a))) input;
  graph:=next;
  reset ();
  incremental rotated

let flatten tree =
  let rows=Array.make n [||] in
  let rec walk = function
    | Leaf(i,a) -> Array.blit a 0 rows i (Array.length a)
    | Branch(l,r) -> walk l;walk r in
  walk tree; rows
(* Traverse the original edges from sources. The application result is
   checked by propagating each allocation separately, including its origin. *)
let check_ref i =
  let adj=Array.make n [] and out=Array.make_matrix n words 0 in
  let removed=Array.sub edits 0 i in
  List.iter(fun (x,y,_) ->
    if not (Array.mem (x,y) removed) then adj.(x)<-y::adj.(x))input;
  let seen=Array.make n (-1) and queue=Array.make n 0 in
  for src=0 to n-1 do
    if not sites || src mod 16=0 then (
      let count=ref 0 in
      let enqueue v=if seen.(v)<>src then (
        seen.(v)<-src;queue.(!count)<-v;incr count;
        if sites then add out.(n-1-v) (src/16)
        else if reverse then add out.(n-1-v) src
        else add out.(src) v) in
      if sites then enqueue src else List.iter enqueue adj.(src);
      while !count>0 do decr count;List.iter enqueue adj.(queue.(!count)) done)
  done; out
let changes a b =
  let num=ref 0 in
  Array.iteri (fun i row -> Array.iteri (fun j bits ->
    let v=ref (bits lxor b.(i).(j)) in
    while !v<>0 do incr num; v:= !v land (!v-1) done) row) a;
  !num
let () =
  set_mode (if mode="count" then Performance else Timing);Gc.full_major();
  let t=Sys.time() in
  prepare();
  let state=ref (if inc then incremental index_of else plain()) in
  let elapsed=ref (Sys.time()-.t) and prev=ref [||] in
  for i=0 to 32 do
    reset_stats();visited:=0;
    let edit=if i>0 then edits.(i-1) else (-1,-1) in
    let start=Sys.time() in
    if split && i=1 then state:=open_ring ()
    else if i>0 then (let submit,_,_,_ = !state in submit (i-1));
    let _,answer,m,longest = !state in
    let out=Sys.opaque_identity (answer()) in
    elapsed:= !elapsed+.(Sys.time()-.start);
    let s=stats() in
    let pairs=if mode="count" || mode="check" then (
      let rows=flatten out in
      (* Restore canonical variable order for oracle and change counts. *)
      let rows=if split && i>0 then
        Array.init n (fun j -> rows.((fst edits.(0)+1+j) mod n))
        else rows in
      if mode="check" then assert(rows=check_ref i);
      let d=if i=0 then 0 else changes !prev rows in
      prev:=rows;d) else 0 in
    Printf.printf "%.0f %d %d %d %d %d %d %d %d %d %d %d\n"
      (!elapsed*.1e6) s.edge_signals s.reevaluations s.misses s.gets s.forces !visited pairs m longest (fst edit) (snd edit)
  done
