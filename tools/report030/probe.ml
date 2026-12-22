(* Report 030. One acyclic plan per process, with fresh state at demand zero. *)
module A = Adapton
module I = Incremental.Make ()
let err x = if x / 100 = 1 then 1 else 0
let calls = ref 0
let eval op xs = incr calls; match op,xs with
 | "join",[a;b] -> a @ b
 | "sort",[a] -> List.stable_sort Int.compare a
 | "merge",[a;b] -> List.merge Int.compare a b
 | "literal",[[kind;_]] -> [if kind=2 then 100 else 0]
 | "plus",[[a];[b]] -> [err a + err b]
 | "decl",[[name;t]] -> [name;0;0;100*t]
 | "use",[[name;_];[a;_;_;x];[b;_;_;y]] -> [name;a;b;err x + err y]
 | "scope",[[t];[_;_;_;_;id;ty]] ->
    let cost = if ty=1 then 0 else 1 in
    let row a b c i k = [t;a;b;c;i;k] in
    (match t with
     | 0 | 7 -> row 0 0 0 id ty
     | 1 | 2 -> row 0 0 0 t 1
     | 3 -> row 0 0 100 2 2
     | 4 -> row id id (2*cost) id ty
     | 5 -> row id 0 cost 3 1
     | 6 -> row id 0 (if id=0 then 301 else (ty-1)*100) id ty
     | _ -> invalid_arg "scope")
 | "take",[[a;b;c;d;_;_]] -> [a;b;c;d]
 | "gate",[[present];stop;a;b] -> if present=1 then a @ b else stop
 | "range",[a;[lo;hi]] -> List.filter (fun i -> i>=lo && i<hi) a
 | _ -> invalid_arg op

let parse file =
 let nodes = ref [] and steps = ref [] and edits = ref [] in
 In_channel.with_open_text file (fun ic ->
  try while true do
   let line = String.split_on_char ' ' (input_line ic) in
   let args = List.map int_of_string (List.tl line) in
   match List.hd line with
   | "ask" -> steps := List.rev !edits :: !steps; edits := []
   | "set" -> edits := (List.hd args,List.tl args) :: !edits
   | op -> nodes := (op,args) :: !nodes
  done with End_of_file -> ());
 Array.of_list (List.rev !nodes), List.rev !steps

let fresh nodes =
 let n = Array.length nodes in
 let v = Array.make n [] in
 fun edits ->
  List.iter (fun (i,x) -> nodes.(i) <- "var",x) edits;
  Array.iteri (fun i (op,args) -> v.(i) <- if op="var" then args
      else eval op (List.map (Array.get v) args)) nodes;
  v.(n-1)

let adapton direct nodes =
 let n = Array.length nodes in
 let reads = Array.make n (fun () -> []) and writes = Hashtbl.create n in
 Array.iteri (fun i (op,args) ->
    let name = A.Symbol.nat (i+1) in
    if op="var" then (
      let c = A.cell name args in
      Hashtbl.add writes i c; reads.(i) <- (fun () -> A.get c))
    else (
      let read = Array.get reads in
      let body = match direct,args with
       | true,[a] -> let f = read a in fun () -> eval op [f ()]
       | true,[a;b] -> let f = read a and g = read b in fun () ->
          let x = f () in eval op [x;g ()]
       | _ -> fun () -> eval op (List.map (fun j -> reads.(j) ()) args)
      in
      let t = A.thunk name body () in
      reads.(i) <- (fun () -> A.force t))) nodes;
 fun edits ->
  List.iter (fun (i,x) -> A.put (Hashtbl.find writes i) x) edits;
  reads.(n-1) ()

let incremental nodes =
 let n = Array.length nodes in
 let vs = Array.make n (I.const []) and writes = Hashtbl.create n in
 Array.iteri (fun i (op,args) ->
    vs.(i) <- if op="var" then (
      let v = I.Var.create args in
      Hashtbl.add writes i v; I.Var.watch v)
    else (
      let deps = List.map (Array.get vs) args in
      let node = match deps with
       | [a] -> I.map a ~f:(fun x -> eval op [x])
       | [a;b] -> I.map2 a b ~f:(fun x y -> eval op [x;y])
       | _ -> I.map (I.all deps) ~f:(eval op)
      in I.set_cutoff node (I.Cutoff.of_equal (=)); node)) nodes;
 let root = I.observe vs.(n-1) in
 fun edits ->
  List.iter (fun (i,x) -> I.Var.set (Hashtbl.find writes i) x) edits;
  I.stabilize (); I.Observer.value_exn root

let () =
 let nodes,steps = parse Sys.argv.(2) in
 let report = Sys.argv.(3)="count" in
 A.set_mode (if report then A.Performance else A.Timing);
 let make = match Sys.argv.(1) with
 | "direct" -> adapton true | "adapton" -> adapton false
 | "incremental" -> incremental | _ -> invalid_arg "method" in
 I.State.set_max_height_allowed I.State.t 2048;
 let now = Mtime_clock.elapsed_ns in
 let t = now () in
 let run = make nodes in
 let times = List.mapi (fun i edits ->
    if report then (calls := 0; A.reset_stats ());
    let gc = if report then Some (Gc.quick_stat ()) else None in
    let start = if i=0 then t else now () in
    let result = Sys.opaque_identity (run edits) in
    let ns = Int64.sub (now ()) start in
    (match gc with
     | Some g ->
       let h = Gc.quick_stat () and s = A.stats () in
       Printf.printf "[%d,%d,%d,%d,%d,%.0f,%d,%d]\n" !calls s.forces s.edge_signals
          s.repair_checks s.aligned_repairs (h.minor_words -. g.minor_words)
          (h.minor_collections-g.minor_collections) (h.major_collections-g.major_collections)
     | None -> ());
    if Sys.argv.(3)="check" then
      Printf.printf "[%s]\n" (String.concat "," (List.map string_of_int result));
    ns) steps in
 if Sys.argv.(3)="time" then List.iter (Printf.printf "%Ld\n") times
