(* The engine's tests (adapton-rs's, ported), symbols hashed as Rust and Fumola hash them, and the merge sort: every
   repair, after removals kept one after another, checked against a sort from scratch. *)

open Adapton_ml
open Adapton
module Lt = Level_tree

let failures = ref 0

let test name f =
  match f () with
  | () -> Printf.printf "ok    %s\n%!" name
  | exception ex ->
      incr failures;
      Printf.printf "FAIL  %s: %s\n%!" name (Printexc.to_string ex)

let check what b = if not b then failwith what
let sym = Symbol.text

(* ---- the engine *)

let add (a, b) = get a + get b
let twice t = 2 * force t
let parity c = get c land 1 = 0
let say t = if force t then "even" else "odd"
let id x = x

let () =
  test "a repair reruns what changed, only" (fun () ->
      reset ();
      reset_stats ();
      let a = cell (sym "a") 1 and b = cell (sym "b") 2 in
      let s = thunk (sym "sum") add (a, b) in
      let d = thunk (sym "double") twice s in
      check "first" (force d = 6);
      check "two misses" ((stats ()).misses = 2);
      put a 10;
      check "repaired" (force d = 24);
      check "two re-evaluations" ((stats ()).reevaluations = 2);
      check "again" (force d = 24);
      check "nothing changed: nothing reruns" ((stats ()).reevaluations = 2));
  test "an unchanged result stops the repair" (fun () ->
      reset ();
      reset_stats ();
      let c = cell (sym "n") 2 in
      let p = thunk (sym "parity") parity c in
      let s = thunk (sym "say") say p in
      check "even" (force s = "even");
      put c 4;
      check "still even" (force s = "even");
      check "parity reran; say was reused" ((stats ()).reevaluations = 1));
  test "names within spaces are distinct" (fun () ->
      reset ();
      let x = within_space (sym "left") (fun () -> cell (sym "x") 1) in
      let y = within_space (sym "right") (fun () -> cell (sym "x") 2) in
      check "distinct" (not (Symbol.equal (cell_name x) (cell_name y)));
      check "both" (get x + get y = 3);
      check "printed" (Symbol.to_string (cell_name x) = "left(x)"));
  test "scratch puts the graph back" (fun () ->
      reset ();
      let c = cell (sym "c") 1 in
      scratch (fun () -> put c 2);
      check "back" (peek c = Some 1));
  test "a thunk put again with an equal argument keeps its result" (fun () ->
      reset ();
      reset_stats ();
      check "7" (memo (sym "t") id 7 = 7);
      check "7 again" (memo (sym "t") id 7 = 7);
      check "one miss" ((stats ()).misses = 1);
      check "8" (memo (sym "t") id 8 = 8);
      check "two misses" ((stats ()).misses = 2))

(* (the README's example) *)
let double c = 2 * get c

let () =
  test "the README's example" (fun () ->
      reset ();
      let c = cell (Symbol.text "input") 21 in
      let t = thunk (Symbol.text "double") double c in
      check "42" (force t = 42);
      put c 50;
      check "100" (force t = 100))

(* ---- symbols and input, as Rust and Fumola make them *)

let () =
  test "symbols hash as Rust's DefaultHasher (SipHash-1-3) over their printed form" (fun () ->
      (* (the hashes rustc's DefaultHasher gives the same strings) *)
      Stdlib.List.iter
        (fun (s, want) -> check s (Siphash.hash s = Int64.of_string want))
        [
          ("x", "0u15078539357604418979"); ("3", "0u12196016605758534998"); ("x(3)", "0u5476185973146935100");
          ("", "0u15130871412783076140"); ("abcdefgh", "0u4574395652268504554");
          ("abcdefghi", "0u17913969820989044453"); ("inputList(inputHead)", "0u697114359015257243");
          ("cmerge(12345)(chunkSort(77))", "0u13571035687066960989");
        ];
      let s = Symbol.call (Symbol.call (sym "cmerge") (Symbol.nat 12345)) (Symbol.call (sym "chunkSort") (Symbol.nat 77)) in
      check "printed" (Symbol.to_string s = "cmerge(12345)(chunkSort(77))");
      check "hashed" (s.h = Int64.to_int (Int64.of_string "0u13571035687066960989")));
  test "levels are geometric" (fun () ->
      let n = 1 lsl 16 in
      let counts = Array.make 8 0 in
      for i = 0 to n - 1 do
        let l = Symbol.whole_level (Symbol.nat i) in
        if l < 8 then counts.(l) <- counts.(l) + 1
      done;
      for l = 0 to 4 do
        let want = float n /. float (2 lsl l) in
        check (Printf.sprintf "level %d" l) (abs_float (float counts.(l) -. want) < want *. 0.1)
      done);
  test "the random input is Fumola's" (fun () ->
      check "randomInput's testGenInput"
        (Random.generate_random_input 10 10
        = [| (1, 470); (2, 0); (3, 1192); (4, 55); (5, 195); (6, 1191); (7, 777); (8, 581); (9, 1306); (10, 545) |]))

(* ---- the merge sort *)

let nat_le (a : int) b = a <= b
let out_body sorted = Lt.chunk_stream_tree (force sorted)

let setup ?(seed = 10) n k sticky_above =
  reset ();
  Lt.set_sticky_level (k + sticky_above);
  let raw = Array.map (fun (i, x) -> (Symbol.nat i, x)) (Random.generate_random_input seed n) in
  let chunks = Lt.chunk_input (Lt.sticky_input raw) k in
  let head = within_space (sym "inputList") (fun () -> cell (sym "inputHead") (List.of_array chunks)) in
  let sorted = within_space (sym "mergeSort") (fun () -> Lt.balanced_chunk_sort_by head k nat_le) in
  (raw, head, sorted)

(* removals kept one after another, the whole output repaired after each and checked against a sort from scratch *)
let kept_removals ?seed n k sticky_above order =
  let raw, head, sorted = setup ?seed n k sticky_above in
  let tree = thunk (sym "OutTree") out_body sorted in
  let removed = Hashtbl.create 16 in
  let want () =
    let v = Array.of_list (Stdlib.List.filteri (fun i _ -> not (Hashtbl.mem removed i)) (Array.to_list (Array.map snd raw))) in
    Array.sort compare v;
    v
  in
  check "first run" (Lt.chunk_tree_vals (force tree) = want ());
  Stdlib.List.iter
    (fun p ->
      Lt.chunk_remove head (Lt.sticky_symbol (fst raw.(p)));
      Hashtbl.replace removed p ();
      if Lt.chunk_tree_vals (force tree) <> want () then
        failwith (Printf.sprintf "n %d, K %d, sticky K+%d: wrong after removing %d (%d removed)" n k sticky_above p (Hashtbl.length removed)))
    order;
  Lt.clear_sticky_level ()

let () =
  test "the sort sorts and repairs correctly" (fun () -> kept_removals 3000 4 8 [ 5; 777; 1500; 2999; 1 ]);
  test "a demand reaches a prefix of the sorted output" (fun () ->
      let raw, _, sorted = setup 3000 4 8 in
      let want = Array.map snd raw in
      Array.sort compare want;
      Stdlib.List.iter
        (fun d ->
          let got = Lt.chunk_tree_vals (Lt.chunk_stream_tree_demand (force sorted) d (3000 / 16) 4) in
          check "non-empty" (Array.length got > 0);
          check "a prefix" (Array.sub want 0 (Array.length got) = got))
        [ Lt.One; Lt.Fraction 0.1; Lt.Fraction 0.5; Lt.All ]);
  test "a repair after a removal reuses most of the sort" (fun () ->
      let raw, head, sorted = setup 3000 4 8 in
      reset_stats ();
      ignore (Lt.chunk_tree_vals (Lt.chunk_stream_tree (force sorted)));
      let first = stats () in
      scratch (fun () ->
          reset_stats ();
          Lt.chunk_remove head (Lt.sticky_symbol (fst raw.(1234)));
          ignore (force sorted);
          let s = stats () in
          check "a quarter of the first run's thunks, at most" (s.misses + s.reevaluations < first.misses / 4)));
  test "reduce_up finds the minimum" (fun () ->
      let raw, head, _ = setup 3000 4 8 in
      let tree = Option.get (within_space (sym "inputTree") (fun () -> Lt.from_list (get head))) in
      let chunk_min _ c = Array.fold_left (fun m (_, x) -> match m with None -> Some x | Some y -> Some (min x y)) None c in
      let min2 _ a b = match (a, b) with None, _ -> b | _, None -> a | Some x, Some y -> Some (min x y) in
      check "min" (Lt.reduce_up (get tree) None chunk_min min2 = Some (Array.fold_left min max_int (Array.map snd raw))));
  (* (adapton-rs's tests/repair_after_reallocation.rs: before its 0.1.1, the sort lost an element after two kept
     removals here, a merge's rest thunk keeping its result after its name moved to another allocator) *)
  test "two removals at the front (adapton-rs's ticket 1048)" (fun () -> kept_removals 60 1 3 [ 0; 1 ]);
  test "many removals, kept" (fun () ->
      kept_removals 300 3 3 (Stdlib.List.init 250 Fun.id);
      for k = 1 to 3 do
        let ps = Stdlib.List.sort_uniq compare (Stdlib.List.init 499 (fun i -> ((i * 7919) + 13) mod 500)) in
        kept_removals 500 k 2 (Stdlib.List.filteri (fun i _ -> i < 200) (Stdlib.List.rev ps))
      done);
  test "small inputs, every removal order drawn at random, kept" (fun () ->
      let rng = Stdlib.Random.State.make [| 95 |] in
      for trial = 1 to 300 do
        let n = 8 + Stdlib.Random.State.int rng 80 and k = 1 + Stdlib.Random.State.int rng 3 in
        let sticky = 2 + Stdlib.Random.State.int rng 2 in
        let order = Array.init n Fun.id in
        for i = n - 1 downto 1 do
          let j = Stdlib.Random.State.int rng (i + 1) in
          let t = order.(i) in
          order.(i) <- order.(j);
          order.(j) <- t
        done;
        let m = 1 + Stdlib.Random.State.int rng (n - 1) in
        kept_removals ~seed:(trial + 1) n k sticky (Array.to_list (Array.sub order 0 m))
      done)

let () =
  if !failures > 0 then (
    Printf.printf "%d failed\n" !failures;
    exit 1)
