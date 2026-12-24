(* Frozen Loop.reduce schedule from 6948167, compiled only into the comparison. *)
open Adapton
open Loop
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
