(* Prepended by run.py: args, now, publish, heap callbacks. *)
open Adapton
module I = Incremental.Make ()
let int i = int_of_string args.(i)
let mode, client, workload = args.(1), args.(2), args.(3)
let groups, k, seed, steps = int 4, int 5, int 6, int 7
let n = 64 * groups
let pair = workload = "share" || workload = "swap"
let check = mode = "check"
let count = mode = "count"
let rng = ref seed
(* Same 24-bit sequence in native and JavaScript. *)
let random n =
  rng := (!rng * 1021 + 12345) land 0xffffff;
  int_of_float (float_of_int !rng *. float_of_int n /. 16777216.)
let left = Array.make (3*n) (-1)
let right = Array.make (3*n) (-1)
let () =
  for i=0 to 3*n-1 do
    let j = i mod 64 in
    if j>0 && (j<=2 || random 5<>0) then left.(i) <- i-1;
    if j>=2 && (j=2 || random 4<>0) then right.(i) <- i-j+random (j-1)
  done

type edit = Select of bool | Fact of int * int
(* Fact (row, omitted row or -1 on restoration). *)
let edits =
  let active = ref (-1) in
  Array.init steps (fun i ->
    match workload with
    | "share" ->
      if i mod 2=0 then active := 2*n + 64*random groups + (if i mod 4=0 then 0 else 2);
      Fact (!active, if i mod 2=0 then !active else -1)
    | "hidden" ->
      (match i mod 6 with
       | 0 -> active := n + 64*random groups; Fact (!active,!active)
       | 1 -> Select true
       | 2 -> Select false
       | 3 -> Fact (!active,-1)
       | 4 -> Select true
       | _ -> Select false)
    | "swap" | "switch" -> Select (i mod 2=0)
    | _ -> invalid_arg workload)

type table = Chunk of string | Join of table * table
type answer = One of int * table | Two of int * table * table
let visits = ref 0 and joins = ref 0 and rows = ref 0
let tabulate lo hi omit =
  if count then (incr visits; rows := !rows + hi-lo);
  let a = Bytes.make (hi-lo) '0' in
  let yes j = j>=0 && Bytes.get a (j-lo)='1' in
  for i=lo to hi-1 do
    if (if i mod 64=0 then i<>omit
        else yes left.(i) || (i<>omit && yes right.(i))) then
      Bytes.set a (i-lo) '1'
  done;
  Chunk (Bytes.unsafe_to_string a)
let join x y = if count then incr joins; Join (x,y)
let order flip x y = if flip then Two (1,y,x) else Two (0,x,y)
let editor flag omit = function Select v -> flag:=v | Fact (_,v) -> omit:=v
let fresh () =
  let flip = ref false and omit = ref (-1) in
  let ask () =
    let table p = tabulate (p*n) ((p+1)*n) !omit in
    let shared = table 2 in
    let goal p = join (table p) shared in
    if pair then order !flip (goal 0) (goal 1)
    else let p=Bool.to_int !flip in One (p,goal p)
  in editor flip omit, ask

(* Predeclare all chunks so lookup of an edit handle is constant time. *)
let chunks () =
  let starts = ref [] in
  for g=3*groups-1 downto 0 do
    if g mod groups=0 || Symbol.whole_level (Symbol.nat (g+1))>=k then
      starts := (64*g):: !starts
  done;
  let a=Array.of_list !starts in
  let owner=Array.make (3*groups) 0 in
  let blocks=Array.mapi (fun j lo ->
    let hi=if j+1=Array.length a then 3*n else a.(j+1) in
    Array.fill owner (lo/64) ((hi-lo)/64) j;
    lo,hi) a in
  blocks,owner
let build blocks owner leaf combine =
  let rec tree lo hi =
    if hi-lo=1 then leaf lo blocks.(lo)
    else let mid=(lo+hi)/2 in
      let l=tree lo mid in let r=tree mid hi in combine l r
  in
  Array.init 3 (fun p -> tree owner.(p*groups) (1+owner.((p+1)*groups-1)))

let adapton () =
  let blocks,owner=chunks () in
  let id=ref 0 in
  let name () = incr id; Symbol.nat !id in
  let flag=cell (name ()) false in
  let src=Array.map (fun _ -> cell (name ()) (-1)) blocks in
  let leaf j (lo,hi) = thunk (name ()) (fun () -> tabulate lo hi (get src.(j))) () in
  let combine l r = thunk (name ()) (fun () ->
    let x=force l in let y=force r in join x y) () in
  let tables=build blocks owner leaf combine in
  let a=combine tables.(0) tables.(2) and b=combine tables.(1) tables.(2) in
  let root=thunk (name ()) (fun () ->
    let flip=get flag in
    if pair then (let x=force a in let y=force b in order flip x y)
    else One (Bool.to_int flip,force (if flip then b else a))) () in
  let edit = function Select v -> put flag v | Fact (i,v) -> put src.(owner.(i/64)) v in
  edit,(fun () -> force root)

let incremental keep =
  let blocks,owner=chunks () in
  let flag=I.Var.create false in
  let src=Array.map (fun _ -> I.Var.create (-1)) blocks in
  let leaf j (lo,hi) =
    let t=I.map (I.Var.watch src.(j)) ~f:(tabulate lo hi) in
    I.set_cutoff t (I.Cutoff.of_equal (=)); t in
  let combine l r = I.map2 l r ~f:join in
  let tables=build blocks owner leaf combine in
  let a=combine tables.(0) tables.(2) and b=combine tables.(1) tables.(2) in
  let watch=I.Var.watch flag in
  let root=I.observe (
    if pair || keep then
      I.map2 watch (I.map2 a b ~f:(fun x y -> x,y)) ~f:(fun flip (x,y) ->
        if pair then order flip x y else One (Bool.to_int flip,if flip then y else x))
    else I.if_ watch ~then_:(I.map b ~f:(fun x -> One (1,x)))
                     ~else_:(I.map a ~f:(fun x -> One (0,x)))) in
  let edit = function Select v -> I.Var.set flag v | Fact (i,v) -> I.Var.set src.(owner.(i/64)) v in
  edit,(fun () -> I.stabilize (); I.Observer.value_exn root)

(* Independent reverse-edge exploration, including every absent answer. *)
let reverse = if not check && mode<>"history" then [||] else (
  let r=Array.make (3*n) [] in
  Array.iteri (fun i j -> if j>=0 then r.(j)<-(i,false)::r.(j)) left;
  Array.iteri (fun i j -> if j>=0 then r.(j)<-(i,true)::r.(j)) right; r)
let verify flip omit answer =
  let seen=Bytes.make (3*n) '0' in
  let rec visit i =
    if Bytes.get seen i='0' then (
      Bytes.set seen i '1';
      Stdlib.List.iter (fun (j,alt) -> if j<>omit || not alt then visit j) reverse.(i))
  in
  for g=0 to 3*groups-1 do if 64*g<>omit then visit (64*g) done;
  let rec compare_at i = function
    | Chunk b ->
      for j=0 to String.length b-1 do assert (String.get b j=Bytes.get seen (i+j)) done;
      i+String.length b
    | Join (x,y) -> compare_at (compare_at i x) y in
  let goal p = function
    | Join (x,s) -> assert (compare_at (p*n) x=(p+1)*n); assert (compare_at (2*n) s=3*n); s
    | _ -> assert false in
  match answer with
  | One (p,x) -> assert (not pair && p=Bool.to_int flip); ignore (goal p x)
  | Two (p,x,y) -> assert (pair && p=Bool.to_int flip); assert (goal p x == goal (1-p) y)

let create () = match client with
 | "fresh" -> fresh ()
 | "adapton" -> adapton ()
 | "select" -> incremental false
 | "keep" -> incremental true
 | _ -> invalid_arg client

let counters () =
  let s=stats () and t=I.State.t in
  [|!visits;!rows;!joins;s.edge_signals;s.repair_checks;s.misses;s.reevaluations;
    I.State.num_nodes_recomputed t; I.State.num_nodes_became_necessary t;
    I.State.num_nodes_became_unnecessary t|]
let strings a=String.concat "," (Array.to_list (Array.map string_of_int a))
let main () =
  let enabled=ref false in assert (enabled:=true;true);
  if not !enabled then failwith "assertions required";
  set_mode (if count then Performance else if mode="history" then History else Timing);
  reset_stats ();
  if mode="heap" then (
    heap_session (left,right,edits) (fun () ->
      let edit,ask=create () in
      let current=ref (ask ()) in
      fun () -> Array.iter (fun e -> edit e; current:=ask ()) edits;
        ignore (Sys.opaque_identity !current))
  ) else (
    let elapsed=Array.make (steps+1) 0. in
    let work=Buffer.create 128 in
    let prev=ref (counters ()) in
    let flag=ref false and omitted=ref (-1) in
    let audit=check || mode="history" in
    Gc.full_major ();
    let start=now () in
    let edit,ask=create () in
    for i=0 to steps do
      if i>0 then edit edits.(i-1);
      let a=ask () in
      elapsed.(i)<-now () -. start;
      if audit then (
        if i>0 then editor flag omitted edits.(i-1);
        verify !flag !omitted a);
      if count then (
        let next=counters () in
        Printf.bprintf work "[%s]%s" (strings (Array.map2 (-) next !prev)) (if i=steps then "" else ",");
        prev:=next)
    done;
    if audit then (
      let mix h v = (h*31+v+1) land 0xffffff in
      let h=Array.fold_left mix (Array.fold_left mix seed left) right in
      let h=Array.fold_left (fun h -> function Select b -> mix h (Bool.to_int b)
        | Fact(i,v) -> mix (mix h i) v) h edits in
      if mode="history" then (
        let log=history () in
        publish (History.to_json log))
      else publish (string_of_int h))
    else if count then (
      let blocks,_=chunks () in
      publish (Printf.sprintf "[[%s],[%s]]"
        (strings (Array.map (fun (l,r)->r-l) blocks)) (Buffer.contents work)))
    else publish ("[" ^ String.concat "," (Array.to_list
      (Array.map (fun x -> Printf.sprintf "%.3f" (x*.1e6)) elapsed)) ^ "]"))

let () = try main () with e -> publish ("ERROR " ^ Printexc.to_string e)
