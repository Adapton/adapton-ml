(* Regular-mode integration gate for Standing.

   One graph holds a Standing loop and ordinary demanded thunks: loop steps
   force ordinary helper thunks, and an ordinary root reads the same cells.
   The same program and edit stream then run in regular mode, with the
   loop as an ordinary Loop.make forced at its root. After every edit both
   runs must give the same step outputs, the same ordinary answer and the
   same set of reevaluated steps, and both must match a from-scratch oracle. *)
open Adapton
module S = Standing

let size = 40
let edits = 300

let scenario ~standing =
  reset ();
  let rng = Stdlib.Random.State.make [|2026|] in
  let cells = Array.init size (fun i -> cell (Symbol.nat (1000 + i)) (i mod 7)) in
  let bias = cell (Symbol.text "bias") 1 in
  let helpers = Array.init (size / 8) (fun g ->
    thunk (Symbol.nat (2000 + g)) (fun () ->
      let s = ref (get bias) in
      for j = 8*g to 8*g + 7 do s := !s + get cells.(j) done;
      !s) ()) in
  let items = Array.init size (fun i -> Symbol.nat (3000 + i), i) in
  let result = Array.make size 0 and calls = ref [] in
  let step before _ i =
    calls := i :: !calls;
    let prev = get before in
    let v = (prev + get cells.(i) + (if i mod 8 = 7 then force helpers.(i / 8) else 0)) mod 1009 in
    result.(i) <- v; v in
  let g = S.group () in
  let demand =
    if standing then (
      let o = S.loop g ~name:(Symbol.text "mixed") items ~init:0 step in
      fun edit -> match edit mod 3 with
        | 0 -> S.stabilize g
        | 1 -> S.stabilize g
        | _ -> S.value o)
    else (
      let lp = Loop.make ~name:(Symbol.text "mixed") items ~init:0 step in
      let root = Option.get lp.root in
      ignore (force root);
      fun _ -> ignore (force root)) in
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
  let log = ref [] in
  let record () =
    let out, total = oracle () in
    let answer = force ordinary in
    assert (result = out && answer = total);
    log := (Stdlib.List.sort compare !calls, Array.copy result, answer) :: !log;
    calls := [] in
  record ();
  for edit = 1 to edits do
    (if edit mod 17 = 0 then (let v = Stdlib.Random.State.int rng 5 in mbias := v; put bias v)
     else (let i = Stdlib.Random.State.int rng size and v = Stdlib.Random.State.int rng 9 in mirror.(i) <- v; put cells.(i) v));
    (* Sometimes the ordinary root demands first, so the two kinds of
       demand interleave in one graph. *)
    if edit mod 3 = 1 then ignore (force ordinary);
    demand edit;
    record ()
  done;
  Stdlib.List.rev !log

let () =
  let a = scenario ~standing:true and b = scenario ~standing:false in
  assert (Stdlib.List.length a = edits + 1);
  Stdlib.List.iteri (fun k ((sa, ra, xa), (sb, rb, xb)) ->
    if sa <> sb then
      failwith (Printf.sprintf "edit %d: Standing reran %d steps, regular mode %d" k
        (Stdlib.List.length sa) (Stdlib.List.length sb));
    assert (ra = rb && xa = xb)) (Stdlib.List.combine a b);
  Printf.printf "standing_mixed: %d edits agree with regular mode%s\n" edits
    (if history_mode () then " (history mode)" else "")
