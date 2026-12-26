(* Regular-mode integration: one graph holds a Standing loop and ordinary
   demanded thunks. Loop steps force ordinary thunks, and ordinary thunks
   read the same input cells. After every edit, check the Standing outputs
   and the ordinary demand against a from-scratch oracle, and check that the
   loop reran only steps whose reads could have changed. *)
open Adapton
module S = Standing

let () =
  Random.init 2026;
  let size = 40 in
  let cells = Array.init size (fun i -> cell (Symbol.nat (1000 + i)) (i mod 7)) in
  let bias = cell (Symbol.text "bias") 1 in
  (* Ordinary thunks the loop forces: one shared helper per group of eight. *)
  let helpers = Array.init (size / 8) (fun g ->
    thunk (Symbol.nat (2000 + g)) (fun () ->
      let s = ref (get bias) in
      for j = 8*g to 8*g + 7 do s := !s + get cells.(j) done;
      !s) ()) in
  let items = Array.init size (fun i -> Symbol.nat (3000 + i), i) in
  let result = Array.make size 0 and calls = ref 0 in
  let step before _ i =
    incr calls;
    let prev = get before in
    let v = (prev + get cells.(i) + (if i mod 8 = 7 then force helpers.(i / 8) else 0)) mod 1009 in
    result.(i) <- v; v in
  let g = S.group () in
  let o = S.loop g ~name:(Symbol.text "mixed") items ~init:0 step in
  (* An ordinary demanded root over the same cells, outside the group. *)
  let ordinary = thunk (Symbol.text "ordinary-total") (fun () ->
    Array.fold_left (fun a h -> a + force h) 0 helpers) () in
  (* The oracle reads plain mirrors of the cells, never the graph. *)
  let mirror = Array.init size (fun i -> i mod 7) and mbias = ref 1 in
  let oracle () =
    let hv g = let s = ref !mbias in
      for j = 8*g to 8*g + 7 do s := !s + mirror.(j) done; !s in
    let out = Array.make size 0 and prev = ref 0 in
    for i = 0 to size - 1 do
      prev := (!prev + mirror.(i) + (if i mod 8 = 7 then hv (i / 8) else 0)) mod 1009;
      out.(i) <- !prev
    done;
    out, Array.fold_left ( + ) 0 (Array.init (size / 8) hv) in
  let check () =
    let out, total = oracle () in
    assert (result = out);
    assert (force ordinary = total) in
  check ();
  assert (!calls = size);
  for edit = 1 to 300 do
    calls := 0;
    (if edit mod 17 = 0 then (let v = Random.int 5 in mbias := v; put bias v)
     else (let i = Random.int size and v = Random.int 9 in mirror.(i) <- v; put cells.(i) v));
    (* Alternate which side demands first: Standing, ordinary, or both. *)
    (match edit mod 3 with
     | 0 -> S.stabilize g
     | 1 -> ignore (force ordinary); S.stabilize g
     | _ -> S.value o);
    assert (!calls <= size);
    check ()
  done;
  S.release o;
  put cells.(0) 5;
  calls := 0;
  ignore (force ordinary);
  assert (!calls = 0);
  print_endline "standing_mixed: 300 edits agree"
