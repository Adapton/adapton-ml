(* Each path is four runs of sites. Internal predecessor links stay fixed.
   The edit names path slots and supplies their new ordered run IDs. *)
open Adapton
module I = Incremental.Make ()
module M = Stdlib.Map.Make(Int)
let int i = int_of_string args.(i)
let mode,client,n,width,seed,steps = args.(1),args.(2),int 3,int 4,int 5,int 6
let linked = Array.length args>7 && (args.(7)="linked" || args.(7)="tree" || args.(7)="root")
let paths = max 2 (n / (4*max 1 width))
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
  (* Keep the first pair through a reversal, a tail exchange and a
     reversal of the receiving path. Other schedules draw fresh slots. *)
  let pair = ref (0,1) in
  let forward = Array.init (steps/2) (fun t ->
    let i = rand paths in
    let j = (i+1+rand (paths-1)) mod paths in
    if t mod 3=0 then pair := (i,j);
    let i,j = if not linked then i,j else
      let x,y = !pair in if t mod 3=2 then y,x else x,y in
    let a = slots.(i) and b = slots.(j) in
    let change =
      if (if linked then t mod 3<>1 else t mod 2=0) then [i,Array.init 4 (fun x -> a.(3-x))]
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
(* Unit-width experiment. Each of the n sites can acquire a new predecessor.
   Keep only touched paths in the driver. Their slot scores replace the
   opening contribution to the aggregate. *)
let score a =
  let x = ref 0 and t = ref 0 in
  for j=0 to 3 do
    x := !x + weights.(a.(j)); t := !t + !x
  done; !t

let sparse_delta use_jsi =
  let table = ref M.empty and total = ref (all score initial) in
  let step changes =
    Stdlib.List.iter (fun (s,a) ->
      let old = match M.find_opt s !table with
        | Some v -> v | None -> score initial.(s) in
      let v = score a in
      total := plus !total (v-old);
      table := M.add s v !table) changes;
    !total in
  if use_jsi then (
    let v = I.Var.create [] in
    observe (I.Var.set v) (I.map (I.Var.watch v) ~f:step))
  else (fun e -> ignore (step e)),(fun () -> !total)

let sparse_graph () =
  let total = ref (all score initial) in
  let old = Hashtbl.create 32 in
  let activate,settle,change,value =
    if client="named" then (
      let cells = Hashtbl.create 128 in
      let name i = Symbol.nat (n+i+1) in
      let alloc _ a =
        links (fun i j ->
          let p = cell (Symbol.nat (i+1)) j in
          Hashtbl.add cells i p;
          ignore (thunk (name i) (fun () ->
            let k = get p in
            weights.(i) + (if k<0 then 0 else force (thunk_at (name k)))) ())) a in
      let read _ a = Array.fold_left (fun t i -> t+force (thunk_at (name i))) 0 a in
      alloc,(fun () -> ()),update (fun i j -> put (Hashtbl.find cells i) j),read)
    else if client="fused" then (
      let slots = Hashtbl.create 32 in
      let alloc s a =
        let v = cell (Symbol.nat (s+1)) a in
        let t = thunk (Symbol.nat (paths+s+1)) (fun () -> score (get v)) () in
        Hashtbl.add slots s (v,t) in
      let change = Stdlib.List.iter (fun (s,a) -> put (fst (Hashtbl.find slots s)) a) in
      alloc,(fun () -> ()),change,(fun s _ -> force (snd (Hashtbl.find slots s))))
    else if client="local" then (
      let vars = Hashtbl.create 32 in
      let alloc s a =
        let v = I.Var.create a in
        Hashtbl.add vars s (v,I.observe (I.map (I.Var.watch v) ~f:score)) in
      let change = Stdlib.List.iter (fun (s,a) -> I.Var.set (fst (Hashtbl.find vars s)) a) in
      alloc,I.stabilize,change,(fun s _ -> I.Observer.value_exn (snd (Hashtbl.find vars s))))
    else (
      let vars = Hashtbl.create 128 and nodes = Hashtbl.create 128 in
      let obs = Hashtbl.create 128 in
      let alloc _ a =
        links (fun i j ->
          let v = I.Var.create j in
          Hashtbl.add vars i v;
          let layer d = I.bind (I.Var.watch v) ~f:(fun k ->
            if k<0 then I.const weights.(i)
            else I.map (Hashtbl.find nodes (k,d)) ~f:((+) weights.(i))) in
          if client="unroll" then (
            Hashtbl.add nodes (i,0) (I.const weights.(i));
            for d=1 to 3 do Hashtbl.add nodes (i,d) (layer (d-1)) done)
          else Hashtbl.add nodes (i,3) (layer 3);
          Hashtbl.add obs i (I.observe (Hashtbl.find nodes (i,3)))) a in
      let change e =
        let set i j = I.Var.set (Hashtbl.find vars i) j in
        if client="cut" then (update (fun i _ -> set i (-1)) e; I.stabilize ());
        update set e in
      let read _ a =
        Array.fold_left (fun t i -> t+I.Observer.value_exn (Hashtbl.find obs i)) 0 a in
      alloc,I.stabilize,change,read) in
  let pending = ref [] in
  let edit e =
    let cold = Stdlib.List.filter (fun (s,_) -> not (Hashtbl.mem old s)) e in
    if cold<>[] then (
      Stdlib.List.iter (fun (s,_) -> activate s initial.(s)) cold;
      settle ();
      Stdlib.List.iter (fun (s,_) ->
        let v = value s initial.(s) in
        if v<>score initial.(s) then failwith "activation";
        Hashtbl.add old s v) cold);
    change e; pending := e in
  let ask () =
    settle ();
    Stdlib.List.iter (fun (s,a) ->
      let v = value s a in
      if mode="check" && v<>score a then failwith "local score";
      total := plus !total (v-Hashtbl.find old s);
      Hashtbl.replace old s v) !pending;
    pending := []; !total in
  edit,ask

let unit_client () = match client with
  | "scan" ->
    let slots = Array.copy initial in apply slots,(fun () -> all score slots)
  | "whole" ->
    let v = I.Var.create initial and slots = ref initial in
    observe (fun changes ->
      slots := Array.copy !slots; apply !slots changes; I.Var.set v !slots)
      (I.map (I.Var.watch v) ~f:(all score))
  | "patch" | "plain" -> sparse_delta (client="patch")
  | _ -> sparse_graph ()

let sizes = ref []
(* The whole forest is one persistent value. Every edit copies the
   affected leaf arrays and their spines, then puts one new root.
   Each version is unique, including on undo. *)
type forest =
  | Leaf of int * int * int array array
  | Fork of int * int * forest * forest
  | Scores of int * int * int array array * int array M.t * int

let blocks k =
  let starts = ref [paths] in
  for i=(paths-1)/128 downto 1 do
    if Symbol.whole_level (Symbol.nat i)>=k then starts := i*128 :: !starts
  done;
  let cuts = Array.of_list (0 :: !starts) in
  let count = Array.length cuts - 1 in
  let lengths = Array.init count (fun i -> cuts.(i+1)-cuts.(i)) in
  if mode="check" then sizes := Array.to_list lengths;
  let rec build i j =
    if j=i+1 then (
      let a = Array.sub initial cuts.(i) lengths.(i) in
      if client="indexed" || client="compact" then Scores (0,cuts.(i),a,M.empty,all score a)
      else Leaf (0,cuts.(i),a))
    else let m=(i+j)/2 in
      Fork (0,cuts.(m),build i m,build m j) in
  build 0 count
let rec replace version tree changes =
  match changes,tree with
  | [],_ -> tree
  | _,Scores (_,lo,a,patches,total) ->
      let apply_one (map,t) (s,next) =
        let prev = match M.find_opt s map with
          | Some v -> v | None -> a.(s-lo) in
        let map = if next=a.(s-lo) then M.remove s map else M.add s next map in
        map,plus t (score next-score prev) in
      let patches,v = Stdlib.List.fold_left apply_one (patches,total) changes in
      Scores (version,lo,a,patches,v)
  | _,Leaf (_,lo,a) ->
      let b = Array.copy a in
      Stdlib.List.iter (fun (s,v) -> b.(s-lo) <- v) changes;
      Leaf (version,lo,b)
  | _,Fork (_,cut,a,b) ->
      let l,r = Stdlib.List.partition (fun (s,_) -> s<cut) changes in
      Fork (version,cut,replace version a l,replace version b r)
(* Same Scores leaves and same K3 cuts as Indexed. Carry the score
   difference back along the copied spine instead of traversing it again
   through a tree of child memos. Only the stable command root is a thunk. *)
let rec opening = function
  | Scores (_,_,_,_,v) -> v
  | Fork (_,_,l,r) -> plus (opening l) (opening r)
  | Leaf _ -> assert false

let rec adjust version tree s next =
  match tree with
  | Scores (_,lo,a,patches,total) ->
      let base = a.(s-lo) in
      let prev = match M.find_opt s patches with
        | Some v -> v | None -> base in
      let patches =
        if next=base then M.remove s patches else M.add s next patches in
      let d = score next - score prev in
      Scores (version,lo,a,patches,plus total d),d
  | Fork (_,cut,a,b) ->
      if s<cut then (
        let a,d = adjust version a s next in Fork (version,cut,a,b),d)
      else (
        let b,d = adjust version b s next in Fork (version,cut,a,b),d)
  | Leaf _ -> assert false

let command start advance =
  let cmd = cell (Symbol.text "edit") (0,start,[]) in
  let root = thunk (Symbol.text "answer") (fun () ->
    let epoch,base,changes = get cmd in
    Stdlib.List.fold_left (advance epoch) base changes) () in
  let current = ref start and version = ref 0 and pending = ref false in
  let submit changes =
    if !pending then invalid_arg "demand before the next edit";
    incr version; pending := true;
    put cmd (!version,!current,changes) in
  let demand () =
    let result = force root in
    current := result; pending := false; snd result in
  submit,demand

let compact k =
  let t = blocks k in
  command (t,opening t) (fun epoch (base,total) (s,next) ->
    let tree,d = adjust epoch base s next in tree,plus total d)

(* Stronger specialization. Only the immutable input and changed slots
   are needed if the sole observable answer is an additive scalar. *)
let overlay () =
  command (M.empty,all score initial) (fun _ (map,total) (s,next) ->
    let prev = match M.find_opt s map with Some v -> v | None -> initial.(s) in
    let map = if next=initial.(s) then M.remove s map else M.add s next map in
    map,plus total (score next - score prev))

let tree_client k =
  let start = blocks k in
  let current = ref start and version = ref 0 in
  let edit send e =
    incr version;
    current := replace !version !current e;
    send !current in
  match client with
  | "tree" ->
      let input = cell (Symbol.text "paths") start in
      let rec visit (id,t) = match t with
        | Scores _ -> assert false
        | Leaf (_,_,a) -> all score a
        | Fork (_,_,a,b) ->
            let l = memo (Symbol.nat (id*2)) visit (id*2,a) in
            plus l (memo (Symbol.nat (id*2+1)) visit (id*2+1,b)) in
      let root = thunk (Symbol.text "sum") (fun () -> visit (1,get input)) () in
      edit (put input),(fun () -> force root)
  | "deferred" | "indexed" ->
      (* One command per demand. The returned snapshot is the base of
         the next command. No graph traversal on the submission path. *)
      let cmd = cell (Symbol.text "edit") (0,start,[]) in
      let rec visit (id,t) = match t with
        | Leaf (_,_,a) -> all score a
        | Scores (_,_,_,_,v) -> v
        | Fork (_,_,a,b) ->
            let l = memo (Symbol.nat (id*2)) visit (id*2,a) in
            plus l (memo (Symbol.nat (id*2+1)) visit (id*2+1,b)) in
      let root = thunk (Symbol.text "answer") (fun () ->
        let epoch,base,changes = get cmd in
        let next = replace epoch base changes in
        next,visit (1,next)) () in
      let submitted = ref false in
      let submit changes =
        if !submitted then invalid_arg "demand before the next edit";
        submitted := true; incr version;
        put cmd (!version,!current,changes) in
      let demand () =
        let next,v = force root in
        current := next; submitted := false; v in
      submit,demand
  | "split" ->
      (* Prewire a map per leaf. Descend only changed spines. *)
      let rec build = function
        | Scores _ -> assert false
        | Leaf (_,_,a) ->
            let v = I.Var.create a in
            I.map (I.Var.watch v) ~f:(all score),
            (function Leaf (_,_,b) -> I.Var.set v b | _ -> assert false)
        | Fork (_,_,a,b) ->
            let l,left = build a in let r,right = build b in
            let send = function
              | Fork (_,_,x,y) ->
                  let changed = function
                    | Leaf (t,_,_) | Scores (t,_,_,_,_) | Fork (t,_,_,_) -> t= !version in
                  if changed x then left x;
                  if changed y then right y
              | _ -> assert false in
            I.map2 l r ~f:plus,send in
      let root,send = build start in observe (edit send) root
  | _ -> invalid_arg client

let create () =
  if client="compact" then compact (int 8) else
  if client="overlay" then overlay () else
  if client="tree" || client="split" || client="deferred" || client="indexed" then tree_client (int 8) else
  if width=0 then unit_client () else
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
  if client="staged" || client="dual" || client="cut" || client="direct" then I.State.set_max_height_allowed I.State.t 2048;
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
        "["^ints answers^","^ints diff^","^ints (Array.of_list !sizes)^"]") in
    try publish (run ()) with exn ->
      publish (Printf.sprintf "ERROR %d %s" !step (Printexc.to_string exn)))
