(* Each path is four runs of sites. Internal predecessor links stay fixed.
   The edit names path slots and supplies their new ordered run IDs. *)
open Adapton
module I = Incremental.Make ()
module M = Stdlib.Map.Make(Int)
let int i = int_of_string args.(i)
let mode,client,n,width,seed,steps = args.(1),args.(2),int 3,int 4,int 5,int 6
let paths = max 2 (n / (4*width))
let segments = 4*paths
let lo i = i*(n/segments) + min i (n mod segments)
let rng = ref seed
let rand m =
  rng := (!rng * 1021 + 12345) land 0xffffff;
  int_of_float (float !rng *. float m /. 16777216.)
let weights = Array.init n (fun _ -> 1 + rand 7)
let initial = Array.init paths (fun i -> Array.init 4 (fun j -> i*4+j))
let edits =
  let slots = Array.copy initial and undo = ref [] in
  let forward = Array.init (steps/2) (fun t ->
    let i = rand paths in
    let j = (i+1+rand (paths-1)) mod paths in
    let a = slots.(i) and b = slots.(j) in
    let change =
      if t mod 2=0 then [i,Array.init 4 (fun x -> a.(3-x))]
      else [i,[|a.(0);a.(1);a.(2);b.(3)|];j,[|b.(0);b.(1);b.(2);a.(3)|]] in
    undo := Stdlib.List.map (fun (s,_) -> s,slots.(s)) change :: !undo;
    Stdlib.List.iter (fun (s,v) -> slots.(s) <- v) change;
    change) in
  Array.append forward (Array.of_list !undo)
let mask = 0xfffffff
let plus a b = (a+b) land mask
let scan a =
  let x = ref 0 and total = ref 0 in
  Array.iter (fun i ->
    for j=lo i to lo (i+1)-1 do
      x := !x+weights.(j); total := plus !total !x
    done) a;
  !x,!total
let summaries () = Array.init segments (fun i -> scan [|i|])
let extend sums i x =
  let w,p = sums.(i) in x+w,plus p (x*(lo (i+1)-lo i))
let path sums a =
  snd (Array.fold_left (fun (x,t) i ->
    let y,p = extend sums i x in y,plus t p) (0,0) a)
let all f a = Array.fold_left (fun t v -> plus t (f v)) 0 a
let apply a changes = Stdlib.List.iter (fun (s,v) -> a.(s) <- v) changes
let fresh () =
  let a = Array.copy initial in
  apply a,(fun () -> all (fun v -> snd (scan v)) a)
let cached sums =
  let a = Array.map (path sums) initial in
  let t = ref (Array.fold_left plus 0 a) in
  (fun changes -> Stdlib.List.iter (fun (s,v) ->
     let p = path sums v in t := plus !t (p-a.(s)); a.(s) <- p) changes),
  (fun () -> !t)
let reduce a join =
  let rec go i j =
    if j=i+1 then a.(i) else
    let m = (i+j)/2 in let l = go i m in let r = go m j in join l r in
  go 0 (Array.length a)
let links f a = Array.iteri (fun j i -> f i (if j=0 then -1 else a.(j-1))) a
let parents () =
  let p = Array.make segments (-1) in
  Array.iter (links (Array.set p)) initial; p
let update set changes = Stdlib.List.iter (fun (_,v) -> links set v) changes

let adapton sums =
  let p = Array.mapi (fun i v -> cell (Symbol.nat (i+1)) v) (parents ()) in
  let name i = Symbol.nat (segments+i+1) in
  let nodes = Array.init segments (fun i ->
    thunk (name i) (fun () ->
      let j = get p.(i) in
      let x = if j<0 then 0 else fst (force (thunk_at (name j))) in
      extend sums i x) ()) in
  let id = ref (2*segments) in
  let root = reduce nodes (fun a b ->
    incr id;
    thunk (Symbol.nat !id) (fun () ->
      let _,l = force a in let _,r = force b in 0,plus l r) ()) in
  update (fun i j -> put p.(i) j),(fun () -> snd (force root))

let observe edit node =
  let o = I.observe node in
  edit,(fun () -> I.stabilize (); I.Observer.value_exn o)
let global sums =
  let state = I.Var.create initial in
  let a = ref initial in
  observe (fun changes ->
    a := Array.copy !a; apply !a changes; I.Var.set state !a)
    (I.map (I.Var.watch state) ~f:(all (path sums)))
let persistent sums =
  let score = path sums in
  let state = I.Var.create [] in
  let table = ref M.empty and total = ref 0 in
  Array.iteri (fun i a ->
    let v = score a in table := M.add i v !table; total := plus !total v) initial;
  observe (I.Var.set state) (I.map (I.Var.watch state) ~f:(fun changes ->
    Stdlib.List.iter (fun (i,a) ->
      let v = score a in total := plus !total (v-M.find i !table);
      table := M.add i v !table) changes;
    !total))
let partitioned sums =
  let vars = Array.map I.Var.create initial in
  let nodes = Array.map (fun v -> I.map (I.Var.watch v) ~f:(path sums)) vars in
  observe (Stdlib.List.iter (fun (s,v) -> I.Var.set vars.(s) v))
    (reduce nodes (fun a b -> I.map2 a b ~f:plus))
let independent sums =
  let vars = Array.map I.Var.create (parents ()) in
  let watch = Array.map I.Var.watch vars in
  let layer prev = Array.mapi (fun i v ->
    let f (x,_) = extend sums i x in
    I.bind v ~f:(fun j -> if j<0 then I.const (f (0,0))
      else I.map (prev j) ~f)) watch in
  let nodes =
    if client="layers" then (
      let a = ref (Array.init segments (fun i -> I.const (extend sums i 0))) in
      for _=1 to 3 do a := layer (Array.get !a) done; !a)
    else (
      let a = ref [||] in a := layer (fun j -> !a.(j)); !a) in
  let edit changes =
    let set i v = I.Var.set vars.(i) v in
    if client="staged" then (
      update (fun i _ -> set i (-1)) changes;
      I.stabilize ());
    update set changes in
  observe edit (reduce (Array.map (fun v -> I.map v ~f:snd) nodes)
    (fun a b -> I.map2 a b ~f:plus))
let create () =
  if client="fresh" then fresh () else
  let sums = summaries () in
  match client with
  | "adapton" -> adapton sums
  | "cached" -> cached sums
  | "global" -> global sums
  | "delta" -> persistent sums
  | "partition" -> partitioned sums
  | "dual" | "staged" | "layers" -> independent sums
  | _ -> invalid_arg client

(* Check by summing each weight times the number of sites downstream,
   including itself. Visit sites in reverse order, without prefix sums. *)
let oracle slots =
  let total = ref 0 in
  Array.iter (fun a ->
    let count = ref 0 in
    for z=3 downto 0 do
      let i = a.(z) in
      for j=lo (i+1)-1 downto lo i do
        incr count; total := plus !total (!count * weights.(j))
      done
    done) slots; !total
let () =
  set_mode (if mode="check" then Performance else if mode="history" then History else Timing);
  reset_stats ();
  if client="staged" || client="dual" then I.State.set_max_height_allowed I.State.t 2048;
  if mode="heap" then heap_session (weights,initial,edits) (fun () ->
    let edit,ask = create () in ignore (ask ());
    fun () -> Array.iter (fun e -> edit e; ignore (Sys.opaque_identity (ask ()))) edits)
  else (
    let step = ref 0 and slots = Array.copy initial in
    let counters () =
      let s = stats () in
      [|s.edge_signals;s.repair_checks;s.reevaluations;
        I.State.num_nodes_created I.State.t;I.State.num_nodes_recomputed I.State.t|] in
    let before = ref [||] and answers = Array.make (steps+1) 0 in
    let time = Array.make (steps+1) 0. in
    Gc.full_major ();
    let run () =
      let start = now () in
      let edit,ask = create () in
      for i=0 to steps do
        step := i;
        if i>0 then edit edits.(i-1);
        let v = ask () in
        time.(i) <- (now ()-.start)*.1e6;
        answers.(i) <- v;
        if mode<>"time" then (
          if i=0 then before := counters () else apply slots edits.(i-1);
          if v<>oracle slots then failwith ("answer mismatch at "^string_of_int i))
      done;
      if mode="history" then History.to_json (history ())
      else if mode="time" then "["^String.concat "," (Array.to_list (Array.map (Printf.sprintf "%.3f") time))^"]"
      else (
        if slots<>initial then failwith "undo";
        let ints a = "["^String.concat "," (Array.to_list (Array.map string_of_int a))^"]" in
        let diff = Array.mapi (fun i x -> x- !before.(i)) (counters ()) in
        "["^ints answers^","^ints diff^"]") in
    try publish (run ()) with exn ->
      publish (Printf.sprintf "ERROR %d %s" !step (Printexc.to_string exn)))
