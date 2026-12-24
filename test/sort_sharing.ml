open Adapton
module T = Level_tree

let sign negative = if negative then -0. else 0.

let check mode =
  set_mode mode;
  (* Equal under compare, observably different to a caller. *)
  let signed = Symbol.text "signed" in
  assert (1. /. force (thunk signed sign false) = infinity);
  assert (1. /. force (thunk signed sign true) = neg_infinity);

  let name = Symbol.text "leaf" in
  let nil = thunk (Symbol.text "nil") T.nil_chunks () in
  let sort xs le = (Option.get (T.leaf_sorted_by name xs nil le)).T.chunk in
  let a = Symbol.text "a" and b = Symbol.text "b" and c = Symbol.text "c" in
  let x = a, 2. and y = b, 0. and z = c, 2. in
  let le (u : float) v = u <= v in
  (* The same name may have held an unrelated thunk. *)
  let id = Symbol.call (Symbol.text "chunkSort") name in
  assert (force (thunk id (fun () -> 42) ()) = 42);
  let original = sort [|x; y; z|] le in
  let snapshot = Array.copy original in
  let smaller = sort [|x; z|] le in
  assert (smaller = [|2., a; 2., c|]);
  assert (smaller.(0) == original.(1) && smaller.(1) == original.(2));
  assert (original = snapshot);
  ignore (sort [|x; y; z|] le);
  let changed = sort [|b, sign true; z|] le in
  assert (1. /. fst changed.(0) = neg_infinity);
  ignore (sort [|x; y; z|] le);
  let reversed = sort [|z; x|] le in
  assert (reversed = [|2., c; 2., a|]);
  let other = Symbol.text "objects" in
  let nil = thunk (Symbol.text "objects-nil") T.nil_chunks () in
  let by_value u v = !u <= !v in
  let objects xs = (Option.get (T.leaf_sorted_by other xs nil by_value)).T.chunk in
  let fresh = ref 1 in
  ignore (objects [|a, ref 1; b, ref 2|]);
  assert (fst (objects [|a, fresh|]).(0) == fresh)

let () = Stdlib.List.iter check [Timing; Performance; History]
