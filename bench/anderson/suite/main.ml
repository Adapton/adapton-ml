(* Fixed topology, with a trace of edits to circuit inputs. *)
open Adapton

external now : unit -> int = "anderson_ns"
let eval op x y =
  match op with
  | 0 -> x + y | 1 -> x - y | 2 -> x * y
  | 3 -> Int.min x y | 4 -> Int.max x y | 5 -> Bool.to_int (x < y)
  | 6 -> (x * y) land 0x3fffffff | 7 -> (x + y) land 0x3fffffff
  | _ -> invalid_arg "gate"

let read c = get c
let gate (op, a, b) =
  let x = force a in
  let y = force b in
  eval op x y

let lookup (index, base) =
  let offset = force index in
  force (thunk_at (Symbol.nat (base + offset)))

let () =
  let next () = int_of_string (read_line ()) in
  let n = next () in
  let m = next () in
  let steps = next () in
  let data = Array.init n (fun _ -> next ()) in
  let gates = Array.init m (fun _ ->
    let op = next () in let a = next () in let b = next () in op, a, b) in
  let trace = Array.init steps (fun _ ->
    Array.init (next ()) (fun _ -> let i = next () in i, next ())) in
  let count = Sys.argv.(1) = "counts" in
  let incremental = count || Sys.argv.(1) = "graph" in
  set_mode (if count then Performance else Timing);
  let graph = lazy (
    let cells = Array.mapi (fun i x -> cell (Symbol.nat i) x) data in
    let nodes = Array.make (n+m) None in
    let node i = Option.get nodes.(i) in
    Array.iteri (fun i c -> nodes.(i) <- Some (thunk (Symbol.nat (n+i)) read c)) cells;
    Array.iteri (fun i (op,a,b) ->
      nodes.(n+i) <- Some (
        let name = Symbol.nat (2*n+i) in
        if op = 8 then thunk name lookup (node a, n+b)
        else thunk name gate (op,node a,node b))) gates;
    cells, node (n+m-1)) in
  let fresh = lazy (Array.append data (Array.make m 0)) in
  let samples = Array.map (fun edits ->
    if count then reset_stats ();
    let start = now () in
    let answer =
      if incremental then (
        let cells, root = Lazy.force graph in
        Array.iter (fun (i,x) -> put cells.(i) x) edits;
        force root)
      else (
        let values = Lazy.force fresh in
        Array.iter (fun (i,x) -> values.(i) <- x) edits;
        Array.iteri (fun i (op,a,b) -> values.(n+i) <- if op = 8 then values.(b + values.(a))
          else eval op values.(a) values.(b)) gates;
        values.(n+m-1)) in
    if count then (
      let s = stats () in
      Printf.printf "%d,%d,%d,%d,%d\n" s.reevaluations answer s.edge_signals
        s.repair_checks s.misses);
    now () - start, answer) trace in
  if not count then Array.iter (fun (ns, answer) -> Printf.printf "%d,%d\n" ns answer) samples
