(* Loops as level trees: a sequence of steps, each with a symbol, expanded into a balanced tree of thunks whose shape
   the symbols' levels determine, as a level tree's (Level_tree; Pugh and Teitelbaum, POPL 1989). A change to one step
   is then repaired along its own path to the root, O(log n) thunks, not by walking every step again.

   A loop passes a value from each step to the next, as [fold_left] does, by destination passing: step [i] reads the
   value before it from a cell (the previous step's destination, or the initial value's), and writes its own into a
   cell named by its symbol. It returns nothing, so no edge depends on a step's result: what a later step depends on is
   its get of that cell, which signals only when the value written really changed (a put of an equal value is matched
   and signals nothing). The tree's thunks force their left subtree, their own step, then their right subtree, so the
   steps run in order and every value is written before the next step reads it.

   Chunks: with [~k], the steps are grouped into chunks, a new chunk starting at each step whose symbol has whole level
   [k] or above (as the merge sort's chunks are cut), about [2^k] steps each. A chunk is one thunk that runs its steps in
   order, each still writing its own destination, and the tree is over the chunks. A larger [k] makes fewer thunks and
   edges to keep and check, and re-runs a whole chunk after an edit to one of its steps. [k = 0] (the default): every
   step its own chunk.

   Names, within the loop's name [n], for a chunk whose first step has symbol [s]: its thunk [n(s-step)], its tree node
   [n(s-node)]; for each step with symbol [s], its destination [n(s-value)]; the initial value's cell [n(init)]. *)

open Engine

type ('x, 's) t = {
  name : Symbol.t;
  symbols : Symbol.t array;
  inputs : 'x array;  (** each step's input, as last given *)
  values : 's cell array;  (** each step's destination *)
  init : 's cell;
  chunks : (int * int) array;  (** each chunk's steps, [first, last + 1) *)
  chunk_of : int array;  (** each step's chunk *)
  root : unit thunk option;  (** the tree; none for no steps *)
  f : 's cell -> Symbol.t -> 'x -> 's;
}

let step_name name s = Symbol.call name (Symbol.tag s "step")
let value_name name s = Symbol.call name (Symbol.tag s "value")
let node_name name s = Symbol.call name (Symbol.tag s "node")

(* a chunk: each of its steps in order, its value from the one before, written to its destination *)
let run_chunk
    ((f, before, steps) : ('s cell -> Symbol.t -> 'x -> 's) * 's cell * (Symbol.t * 'x * 's cell) array) =
  ignore
    (Array.fold_left
       (fun before (s, x, dest) ->
         put dest (f before s x);
         dest)
       before steps)

(* a tree node: its left subtree, its chunk, its right subtree, in that order *)
let run_node ((l, chunk, r) : unit thunk option * unit thunk * unit thunk option) =
  Option.iter force l;
  force chunk;
  Option.iter force r

let chunk_thunk lp c =
  let first, stop = lp.chunks.(c) in
  let before = if first = 0 then lp.init else lp.values.(first - 1) in
  let steps = Array.init (stop - first) (fun j -> (lp.symbols.(first + j), lp.inputs.(first + j), lp.values.(first + j))) in
  thunk (step_name lp.name lp.symbols.(first)) run_chunk (lp.f, before, steps)

(* in each range of chunks, the chunk whose first symbol has the highest level (the first, on a tie) splits it *)
let rec tree lp thunks lo hi =
  if lo >= hi then None
  else begin
    let level c = Symbol.level lp.symbols.(fst lp.chunks.(c)) in
    let split = ref lo in
    for c = lo + 1 to hi - 1 do
      if level c > level !split then split := c
    done;
    let c = !split in
    let l = tree lp thunks lo c and r = tree lp thunks (c + 1) hi in
    Some (thunk (node_name lp.name lp.symbols.(fst lp.chunks.(c))) run_node (l, thunks.(c), r))
  end

(** [make ~name ?k items ~init f]: the loop over [items], each a step's symbol and input, from the initial value
    [init], step [i] computing [f before s x] from the cell [before] holding the value before it; chunked at whole level
    [k] (default 0: a chunk a step). Nothing runs until [run]. [f] should be a top-level function, so that its thunks
    are the same across a re-run (a closure made afresh is a new thunk each time). *)
let make ~name ?(k = 0) (items : (Symbol.t * 'x) array) ~(init : 's) (f : 's cell -> Symbol.t -> 'x -> 's) : ('x, 's) t =
  let n = Array.length items in
  let symbols = Array.map fst items and inputs = Array.map snd items in
  let values = Array.map (fun s -> (cell_at (value_name name s) : 's cell)) symbols in
  let init = cell (Symbol.call name (Symbol.text "init")) init in
  let starts = Stdlib.List.filter (fun i -> i = 0 || Symbol.whole_level symbols.(i) >= k) (Stdlib.List.init n Fun.id) in
  let starts = Array.of_list starts in
  let chunks = Array.mapi (fun c a -> (a, if c + 1 < Array.length starts then starts.(c + 1) else n)) starts in
  let chunk_of = Array.make n 0 in
  Array.iteri (fun c (a, b) -> for i = a to b - 1 do chunk_of.(i) <- c done) chunks;
  let lp = { name; symbols; inputs; values; init; chunks; chunk_of; root = None; f } in
  let thunks = Array.init (Array.length chunks) (chunk_thunk lp) in
  { lp with root = tree lp thunks 0 (Array.length chunks) }

(** Bring the loop up to date (the first time, run every step in order; after a change, repair the paths the change
    marked) and return the last value. *)
let run (lp : ('x, 's) t) : 's =
  Option.iter force lp.root;
  let n = Array.length lp.values in
  get (if n = 0 then lp.init else lp.values.(n - 1))

(** Give step [i] a new input; [run] then repairs from it (its whole chunk re-runs). *)
let replace (lp : ('x, 's) t) i (x : 'x) =
  lp.inputs.(i) <- x;
  ignore (chunk_thunk lp lp.chunk_of.(i))

(** The cell holding the value after step [i]. *)
let value_after (lp : ('x, 's) t) i = lp.values.(i)

(** The number of chunks. *)
let chunk_count (lp : ('x, 's) t) = Array.length lp.chunks

(* A balanced data dependency tree within the ordinary Loop schedule.
   In postorder, the preceding destination of a join is its right child.
   A leaf ignores that destination, so siblings can be repaired independently. *)
type ('x, 's) reduction_step =
  | Partial of ('x -> 's) * 'x
  | Merge of ('s -> 's -> 's) * 's cell

let reduce_step before _ = function
  | Partial (leaf, x) -> leaf x
  | Merge (combine, left) ->
      let l = get left in
      let r = get before in
      combine l r

(** [reduce ~name ~empty ~leaf ~combine items] schedules a midpoint tree over
    ordered, distinctly named inputs. Demand the result with [run]. [empty]
    is returned only for zero inputs. A singleton calls only [leaf].
    [combine] receives the left result first. For agreement with any other
    grouping it must be associative, but need not commute.

    Keep the layout fixed and edit the cells read by [leaf]. The resulting
    loop contains internal steps too, so [replace] and [value_after] use
    schedule positions, not input positions. As for [make], prefer stable
    top-level functions. *)
let reduce ~name ~empty ~leaf ~combine items =
  let n = Array.length items in
  let seen = Hashtbl.create n in
  Array.iter (fun (s, _) ->
      if Hashtbl.mem seen s then invalid_arg "Loop.reduce: duplicate input name";
      Hashtbl.add seen s ()) items;
  let tasks = ref [] in
  let emit symbol task =
    tasks := (symbol, task) :: !tasks;
    cell_at (value_name name symbol)
  in
  let rec schedule lo hi =
    if hi - lo = 1 then
      let s, x = items.(lo) in
      emit (Symbol.tag s "partial") (Partial (leaf, x))
    else (
      let mid = lo + ((hi - lo) / 2) in
      let left = schedule lo mid in
      ignore (schedule mid hi);
      (* Every boundary occurs at exactly one internal node. *)
      emit (Symbol.tag (fst items.(mid)) "merge") (Merge (combine, left)))
  in
  if n > 0 then ignore (schedule 0 n);
  make ~name (Array.of_list (Stdlib.List.rev !tasks)) ~init:empty reduce_step
