open Adapton

(* The live edge sequence can change without changing its length. Exercise
   exact reuse, inserted reads, dropped reads and different access orders. *)
let switching () =
  reset ();
  let key = cell (Symbol.text "selector") 0 in
  let a = cell (Symbol.nat 1) 1 and b = cell (Symbol.nat 2) 2 and c = cell (Symbol.nat 3) 3 in
  let pair x y = let left = get x in 10 * left + get y in
  let root = thunk (Symbol.text "switch") (fun () ->
      match get key with
      | 0 -> pair a b
      | 1 -> pair b c
      | 2 -> pair c b
      | 3 -> get b
      | _ -> let x = get a in 100 * x + pair b c) () in
  assert (force root = 12);
  put a 4;
  assert (force root = 42);
  put key 1;
  assert (force root = 23);
  put a 5;
  reset_stats ();
  assert (force root = 23 && (stats ()).reevaluations = 0);
  put key 2;
  assert (force root = 32);
  put key 3;
  assert (force root = 2);
  put key 4;
  assert (force root = 523);
  put c 8;
  assert (force root = 528);
  put b 9;
  assert (force root = 598)

let cycle () =
  reset ();
  let name = Symbol.text "recursive" in
  let recurse = ref true in
  let t = thunk name (fun () ->
      if !recurse then scratch (fun () -> force (thunk_at name)) else 42) () in
  (match force t with
   | exception Failure _ -> ()
   | _ -> failwith "scratch lost the active evaluation");
  recurse := false;
  assert (force t = 42);
  assert (force t = 42)

(* A wide diamond grows the signal stack. An equal recomputed result
   still receives the same signals and incurs the same alignment checks. *)
let diamond mode =
  reset ();
  let width = 129 in
  let input = cell (Symbol.text "input") 0 in
  let children = Array.init width (fun i ->
      thunk (Symbol.nat i) (fun c -> get c mod 2) input) in
  let total = thunk (Symbol.text "total") (fun () ->
      Array.fold_left (fun n t -> n + force t) 0 children) () in
  assert (force total = 0);
  reset_stats ();
  put input 2;
  assert (force total = 0);
  let s = stats () in
  if mode = Timing then assert (Array.for_all ((=) 0) (count_vector_v8 ()))
  else begin
    (* History also records the outer demand. Counters omit its edge. *)
    assert (s.edge_signals = 2 * width);
    assert (s.repair_checks = 2 * width);
    assert (s.reevaluations = width && s.aligned_repairs = 1)
  end;
  put input 3;
  assert (force total = width);
  if mode <> History then assert ((history ()).events = [])

let () =
  Stdlib.List.iter (fun mode ->
      set_mode mode;
      switching ();
      cycle ();
      diamond mode) [Timing; Performance; History]
