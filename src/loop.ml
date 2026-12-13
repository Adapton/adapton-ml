(* Loops as level trees: a sequence of steps, each with a symbol, expanded into a balanced tree of thunks whose shape
   the symbols' levels determine, as a level tree's (Level_tree; Pugh and Teitelbaum, POPL 1989). A change to one step
   is then repaired along its own path to the root, O(log n) thunks, not by walking every step again.

   A loop passes a value from each step to the next, as [fold_left] does, by destination passing: step [i] reads the
   value before it from a cell (the previous step's destination, or the initial value's), and writes its own into a
   cell named by its symbol. It returns nothing, so no edge depends on a step's result: what a later step depends on is
   its get of that cell, which signals only when the value written really changed (a put of an equal value is matched
   and signals nothing). The tree's thunks force their left subtree, their own step, then their right subtree, so the
   steps run in order and every value is written before the next step reads it.

   Names, within the loop's name [n], for a step with symbol [s]: its thunk [n(s-step)], its destination [n(s-value)],
   its tree node [n(s-node)]; the initial value's cell [n(init)]. *)

open Engine

type ('x, 's) t = {
  name : Symbol.t;
  symbols : Symbol.t array;
  values : 's cell array;  (** each step's destination *)
  init : 's cell;
  root : unit thunk option;  (** the tree; none for no steps *)
  f : 's cell -> Symbol.t -> 'x -> 's;
}

let step_name name s = Symbol.call name (Symbol.tag s "step")
let value_name name s = Symbol.call name (Symbol.tag s "value")
let node_name name s = Symbol.call name (Symbol.tag s "node")

(* a step: its value, from the one before, written to its destination *)
let run_step ((f, before, s, x, dest) : ('s cell -> Symbol.t -> 'x -> 's) * 's cell * Symbol.t * 'x * 's cell) =
  put dest (f before s x)

(* a tree node: its left subtree, its step, its right subtree, in that order *)
let run_node ((l, step, r) : unit thunk option * unit thunk * unit thunk option) =
  Option.iter force l;
  force step;
  Option.iter force r

let step_thunk lp i x =
  let s = lp.symbols.(i) in
  let before = if i = 0 then lp.init else lp.values.(i - 1) in
  thunk (step_name lp.name s) run_step (lp.f, before, s, x, lp.values.(i))

(* in each range, the step whose symbol has the highest level (the first, on a tie) splits it *)
let rec tree lp steps lo hi =
  if lo >= hi then None
  else begin
    let split = ref lo in
    for i = lo + 1 to hi - 1 do
      if Symbol.level lp.symbols.(i) > Symbol.level lp.symbols.(!split) then split := i
    done;
    let s = !split in
    let l = tree lp steps lo s and r = tree lp steps (s + 1) hi in
    Some (thunk (node_name lp.name lp.symbols.(s)) run_node (l, steps.(s), r))
  end

(** [make ~name items ~init f]: the loop over [items], each a step's symbol and input, from the initial value [init],
    step [i] computing [f before s x] from the cell [before] holding the value before it. Nothing runs until [run].
    [f] should be a top-level function, so that its thunks are the same across a re-run (a closure made afresh is a
    new thunk each time). *)
let make ~name (items : (Symbol.t * 'x) array) ~(init : 's) (f : 's cell -> Symbol.t -> 'x -> 's) : ('x, 's) t =
  let symbols = Array.map fst items in
  let values = Array.map (fun s -> (cell_at (value_name name s) : 's cell)) symbols in
  let init = cell (Symbol.call name (Symbol.text "init")) init in
  let lp = { name; symbols; values; init; root = None; f } in
  let steps = Array.mapi (fun i (_, x) -> step_thunk lp i x) items in
  { lp with root = tree lp steps 0 (Array.length items) }

(** Bring the loop up to date (the first time, run every step in order; after a change, repair the paths the change
    marked) and return the last value. *)
let run (lp : ('x, 's) t) : 's =
  Option.iter force lp.root;
  let n = Array.length lp.values in
  get (if n = 0 then lp.init else lp.values.(n - 1))

(** Give step [i] a new input; [run] then repairs from it. *)
let replace (lp : ('x, 's) t) i (x : 'x) = ignore (step_thunk lp i x)

(** The cell holding the value after step [i]. *)
let value_after (lp : ('x, 's) t) i = lp.values.(i)
