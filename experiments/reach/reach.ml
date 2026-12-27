(* Grid reachability under small edits: an experiment inspired by Gnome Dig, a game written in Hazel (README.md here).

   A board is N x N squares, each open or a wall. The answer is the set of open squares reachable from square 0
   (the top-left corner) through open squares, moving up, down, left or right. An edit toggles one square (dig a wall
   open, or close an open square), and after each edit the client wants the whole answer again.

   Four strategies, each giving the same answer:
     naive     from scratch, as Gnome Dig does it: the visited set is a list, looked up linearly for every in-bounds
               neighbour, and the frontier is rebuilt by appending; quadratic on an open board.
     indexed   from scratch with a visited array and a queue: linear, the honest baseline.
     adapton   one cell per square; the board is cut into B x B tiles. A tile's summary thunk labels the tile's open
               squares by their connected component within the tile. One global thunk joins the summaries along tile
               borders (union-find over components, not squares) and says which components reach square 0. A
               projection thunk per tile picks its tile's entry out of that, and an output thunk per tile turns its
               summary and entry into the tile's reachable squares. The client forces every output thunk.
     standing  the same DAG as a Standing region (one input per square, map/all nodes, structural equality).

   Reachability is cyclic (a square reaches its neighbour and back), so it cannot be one memoized thunk per square
   over its neighbours' thunks: forcing would loop. The tiles keep the cyclic part inside a thunk's body, where a
   flood fill is ordinary code.

     reach.exe                 the correctness check (dune test): random edit sequences, every strategy equal after every edit
     reach.exe bench SIZES K ROUNDS B OUTDIR
         SIZES like 16,32,64,128; K edits per workload; writes OUTDIR/times.csv and OUTDIR/counts.csv *)
open Adapton

(* ---- boards ---- *)

let neighbours n i f =
  let x = i mod n and y = i / n in
  if x > 0 then f (i - 1);
  if x < n - 1 then f (i + 1);
  if y > 0 then f (i - n);
  if y < n - 1 then f (i + n)

(* Work counters for the scratch strategies: neighbour checks, and (naive) list comparisons. *)
let steps = ref 0
let evaluations = ref (fun () -> 0)  (* the running Standing region's count, for the counts pass *)

(* ---- naive, mirroring Gnome Dig ---- *)

let naive n (board : bool array) : bool array =
  let out = Array.make (n * n) false in
  if board.(0) then begin
    let mem x l = Stdlib.List.exists (fun y -> incr steps; y = x) l in
    let visited = ref [ 0 ] and frontier = ref [ 0 ] in
    while !frontier <> [] do
      let next = ref [] in
      Stdlib.List.iter (fun i ->
        neighbours n i (fun j ->
          incr steps;
          if board.(j) && not (mem j !visited) then begin
            visited := !visited @ [ j ];
            next := !next @ [ j ]
          end)) !frontier;
      frontier := !next
    done;
    Stdlib.List.iter (fun i -> out.(i) <- true) !visited
  end;
  out

(* ---- indexed ---- *)

let indexed n (board : bool array) : bool array =
  let out = Array.make (n * n) false in
  if board.(0) then begin
    let queue = Array.make (n * n) 0 in
    let head = ref 0 and tail = ref 1 in
    out.(0) <- true;
    while !head < !tail do
      let i = queue.(!head) in
      incr head;
      neighbours n i (fun j ->
        incr steps;
        if board.(j) && not out.(j) then (out.(j) <- true; queue.(!tail) <- j; incr tail))
    done
  end;
  out

(* ---- tiles: the pure functions both Adapton strategies share ---- *)

(* Labels of one tile's squares: -1 for a wall, else its component within the tile, numbered 0, 1, ... *)
let label b (sq : bool array) : int array * int =
  let lab = Array.make (b * b) (-1) in
  let count = ref 0 in
  let stack = Array.make (b * b) 0 in
  for s = 0 to b * b - 1 do
    if sq.(s) && lab.(s) < 0 then begin
      let c = !count in
      incr count;
      lab.(s) <- c;
      let top = ref 1 in
      stack.(0) <- s;
      while !top > 0 do
        decr top;
        let i = stack.(!top) in
        neighbours b i (fun j -> if sq.(j) && lab.(j) < 0 then (lab.(j) <- c; stack.(!top) <- j; incr top))
      done
    end
  done;
  (lab, !count)

(* Join the tiles' summaries: for each tile, which of its components reach square 0. [t] tiles to a side. *)
let join b t (sums : (int array * int) array) : bool array array =
  let off = Array.make (t * t + 1) 0 in
  Array.iteri (fun k (_, c) -> off.(k + 1) <- off.(k) + c) sums;
  let parent = Array.init off.(t * t) Fun.id in
  let rec find x = let p = parent.(x) in if p = x then x else (let r = find p in parent.(x) <- r; r) in
  let union a c = let a = find a and c = find c in if a <> c then parent.(a) <- c in
  for ty = 0 to t - 1 do
    for tx = 0 to t - 1 do
      let k = ty * t + tx in
      let la, _ = sums.(k) in
      if tx < t - 1 then begin
        let lr, _ = sums.(k + 1) in
        for r = 0 to b - 1 do
          let x = la.(r * b + b - 1) and y = lr.(r * b) in
          if x >= 0 && y >= 0 then union (off.(k) + x) (off.(k + 1) + y)
        done
      end;
      if ty < t - 1 then begin
        let ld, _ = sums.(k + t) in
        for c = 0 to b - 1 do
          let x = la.((b - 1) * b + c) and y = ld.(c) in
          if x >= 0 && y >= 0 then union (off.(k) + x) (off.(k + t) + y)
        done
      end
    done
  done;
  let start = (fst sums.(0)).(0) in
  Array.init (t * t) (fun k ->
    Array.init (snd sums.(k)) (fun c -> start >= 0 && find (off.(k) + c) = find start))

let tile_out ((lab, _) : int array * int) (r : bool array) = Array.map (fun l -> l >= 0 && r.(l)) lab

(* Square s of tile k, as an index into the board. *)
let square n b k s = let t = n / b in ((k / t) * b + s / b) * n + (k mod t) * b + s mod b

let assemble n b (tiles : bool array array) =
  let out = Array.make (n * n) false in
  Array.iteri (fun k a -> Array.iteri (fun s v -> if v then out.(square n b k s) <- true) a) tiles;
  out

(* ---- adapton: named cells and thunks ---- *)

type ctx = {
  n : int; b : int; t : int;
  cells : bool cell array;
  mutable sums : (int array * int) thunk array;
  mutable glob : bool array array thunk option;
  mutable projs : bool array thunk array;
}

let cx : ctx option ref = ref None
let ctx () = Option.get !cx

(* Top-level bodies, so each thunk keeps its identity; the argument is the tile's index. *)
let sum_body k =
  let c = ctx () in
  label c.b (Array.init (c.b * c.b) (fun s -> get c.cells.(square c.n c.b k s)))
let glob_body () = let c = ctx () in join c.b c.t (Array.map force c.sums)
let proj_body k = (force (Option.get (ctx ()).glob)).(k)
let out_body k = let c = ctx () in tile_out (force c.sums.(k)) (force c.projs.(k))

let adapton_build n b (board : bool array) =
  let t = n / b in
  let nm s i = Symbol.text (s ^ string_of_int i) in
  let cells = Array.mapi (fun i v -> cell (nm "sq" i) v) board in
  let c = { n; b; t; cells; sums = [||]; glob = None; projs = [||] } in
  cx := Some c;
  c.sums <- Array.init (t * t) (fun k -> thunk (nm "sum" k) sum_body k);
  c.glob <- Some (thunk (Symbol.text "join") glob_body ());
  c.projs <- Array.init (t * t) (fun k -> thunk (nm "proj" k) proj_body k);
  let outs = Array.init (t * t) (fun k -> thunk (nm "out" k) out_body k) in
  let demand () = Array.map force outs in
  ((fun i v -> put cells.(i) v), demand)

(* ---- standing: the same DAG as a fixed region ---- *)

let standing_build n b (board : bool array) =
  let t = n / b in
  let module S = Standing in
  let r = S.create ~clock:(Symbol.text "reach-clock") in
  let inputs = Array.map (S.input r) board in
  let eq x = S.set_equal x ( = ); x in
  let sums = Array.init (t * t) (fun k ->
    eq (S.map (S.all (Stdlib.List.init (b * b) (fun s -> S.watch inputs.(square n b k s))))
          ~f:(fun l -> label b (Array.of_list l)))) in
  let glob = S.map (S.all (Array.to_list sums)) ~f:(fun l -> join b t (Array.of_list l)) in
  let outs = Array.init (t * t) (fun k ->
    let proj = eq (S.map glob ~f:(fun a -> a.(k))) in
    eq (S.map2 sums.(k) proj ~f:tile_out)) in
  let g = S.group () in
  let obs = S.observe_local g (S.map (S.all (Array.to_list outs)) ~f:Array.of_list) in
  ((fun i v -> S.set inputs.(i) v), (fun () -> S.stabilize g; S.value obs), (fun () -> S.evaluations r))

(* ---- boards and workloads ---- *)

let rng = ref 1
let rand bound = rng := (!rng * 48271) mod 2147483647; !rng mod bound

(* A board with about a quarter walls, square 0 open. *)
let random_board n seed =
  rng := seed;
  let a = Array.init (n * n) (fun _ -> rand 4 <> 0) in
  a.(0) <- true; a

(* local: K random squares toggled. worst: a wall down the middle column; each edit opens or closes one square of it,
   so half the board becomes reachable, then unreachable again. *)
let workload kind n k seed =
  let board = random_board n seed in
  match kind with
  | "local" -> (board, Array.init k (fun _ -> 1 + rand (n * n - 1)))
  | "worst" ->
      let mid = n / 2 in
      for y = 0 to n - 1 do board.(y * n + mid) <- false; board.(y * n + mid - 1) <- true done;
      for y = 0 to n - 1 do board.(y * n + mid + 1) <- true done;
      (board, Array.init k (fun _ -> (n / 2) * n + mid))
  | _ -> failwith "workload"

(* ---- correctness check ---- *)

let check () =
  set_mode Performance;
  let trials = ref 0 in
  Stdlib.List.iter (fun (n, b) ->
    for seed = 1 to 12 do
      reset ();
      let board = random_board n (seed * 7919 + n) in
      let set_a, dem_a = adapton_build n b (Array.copy board) in
      let set_s, dem_s, _ = standing_build n b (Array.copy board) in
      let compare_all () =
        let want = indexed n board in
        if naive n board <> want then failwith "naive differs";
        if assemble n b (dem_a ()) <> want then failwith (Printf.sprintf "adapton differs n=%d b=%d" n b);
        if assemble n b (dem_s ()) <> want then failwith "standing differs";
        incr trials
      in
      compare_all ();
      for _ = 1 to 60 do
        (* mostly single toggles, sometimes square 0, sometimes a burst of several before one demand *)
        let burst = if rand 5 = 0 then 1 + rand 4 else 1 in
        for _ = 1 to burst do
          let i = if rand 15 = 0 then 0 else rand (n * n) in
          board.(i) <- not board.(i);
          set_a i board.(i); set_s i board.(i)
        done;
        compare_all ()
      done
    done) [ (4, 2); (8, 4); (8, 8); (12, 4); (16, 4); (16, 8) ];
  Printf.printf "reach: %d answers equal (naive, indexed, adapton, standing)\n" !trials

(* ---- bench ---- *)

let now () = Unix.gettimeofday ()

let bench sizes k rounds b dir =
  let times = open_out (Filename.concat dir "times.csv") and counts = open_out (Filename.concat dir "counts.csv") in
  output_string times "workload,size,tile,round,strategy,edit,us\n";
  output_string counts "workload,size,tile,strategy,edit,steps,forces,misses,reevaluations,reuses,signals,evaluations\n";
  let strategies = [| "naive"; "indexed"; "adapton"; "standing" |] in
  Stdlib.List.iter (fun kind ->
    Stdlib.List.iter (fun n ->
      let b = min b n in
      (* One run of one strategy: edit 0 is the first build and demand; edit e the e-th toggle and demand.
         Calls [record e] after each. *)
      let run strat record =
        reset (); steps := 0; evaluations := (fun () -> 0);
        let board, edits = workload kind n k (n * 31 + 7) in
        let checksum = ref 0 in
        let use a = Array.iter (fun v -> if v then incr checksum) a in
        let start = now () in
        (match strat with
         | "naive" | "indexed" ->
             let f = if strat = "naive" then naive else indexed in
             use (f n board); record 0 start;
             Array.iteri (fun e i -> let t0 = now () in board.(i) <- not board.(i); use (f n board); record (e + 1) t0) edits
         | "adapton" ->
             let set, demand = adapton_build n b board in
             Array.iter use (demand ()); record 0 start;
             Array.iteri (fun e i ->
               let t0 = now () in board.(i) <- not board.(i); set i board.(i);
               Array.iter use (demand ()); record (e + 1) t0) edits
         | _ ->
             let set, demand, ev = standing_build n b board in
             evaluations := ev;
             Array.iter use (demand ()); record 0 start;
             Array.iteri (fun e i ->
               let t0 = now () in board.(i) <- not board.(i); set i board.(i);
               Array.iter use (demand ()); record (e + 1) t0) edits);
        !checksum
      in
      (* Counts: one pass in Performance mode, the engine's counts per edit. *)
      Array.iter (fun strat ->
        set_mode Performance;
        let last_steps = ref 0 and last_evals = ref 0 in
        ignore (run strat (fun e _ ->
          let s = stats () in
          Printf.fprintf counts "%s,%d,%d,%s,%d,%d,%d,%d,%d,%d,%d,%d\n" kind n b strat e (!steps - !last_steps)
            s.forces s.misses s.reevaluations s.reuses s.edge_signals (!evaluations () - !last_evals);
          last_steps := !steps; last_evals := !evaluations (); reset_stats ())))
        strategies;
      (* Times: rounds in Timing mode, the strategies' order rotated each round. *)
      let sums = Hashtbl.create 4 in
      for round = 1 to rounds do
        for j = 0 to 3 do
          let strat = strategies.((j + round) mod 4) in
          set_mode Timing;
          Gc.full_major ();
          let cs = run strat (fun e t0 ->
            Printf.fprintf times "%s,%d,%d,%d,%s,%d,%.1f\n" kind n b round strat e ((now () -. t0) *. 1e6)) in
          (match Hashtbl.find_opt sums round with
           | Some c when c <> cs -> failwith "strategies disagree"
           | _ -> Hashtbl.replace sums round cs)
        done
      done;
      flush times; flush counts;
      Printf.printf "%s %d done\n%!" kind n) sizes) [ "local"; "worst" ];
  close_out times; close_out counts

let () =
  match Array.to_list Sys.argv with
  | [ _ ] -> check ()
  | [ _; "bench"; sizes; k; rounds; b; dir ] ->
      bench (Stdlib.List.map int_of_string (String.split_on_char ',' sizes))
        (int_of_string k) (int_of_string rounds) (int_of_string b) dir
  | _ -> prerr_endline "usage: reach.exe | reach.exe bench SIZES K ROUNDS B OUTDIR"; exit 2
