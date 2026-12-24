(* The engine's tests (adapton-rs's, ported), symbols hashed as Rust and Fumola hash them, and the merge sort: every
   repair, after removals kept one after another, checked against a sort from scratch. *)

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
  test "repeated removals within large sort leaves agree with a fresh full sort" (fun () ->
      kept_removals ~seed:3 2048 10 8 (Stdlib.List.init 24 (fun i -> i + 1)));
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

(* ---- history mode's log against Fumola's own tests' expected events (crates/fumola/tests/test_adapton_graphical.rs):
   the same events, edge ids, node ids and meta-times, as adapton-rs's tests/history.rs checks too *)

let n i m : History.node_id = { space = Some (Symbol.nat i); meta_time = m }
let events () = (Adapton.history ()).events
let forty_four () = 44
let outer () = memo (Symbol.nat 2) forty_four ()
let read c = get c
let env_mode = !Adapton.mode

(* the mode for the tests that need no history: the environment's, Fast or Performance *)
let perf_mode = if env_mode = Adapton.History then Adapton.Performance else env_mode

let () =
  test "history: Fumola's test_events" (fun () ->
      Adapton.set_mode History;
      check "44" (force (thunk (Symbol.nat 1) outer ()) = 44);
      check "events"
        (events ()
        = History.
            [
              (1, Add_node (n 1 1)); (1, Add_edge 1001); (2, Add_edge 1002); (2, Force_begin (1002, None));
              (3, Add_node (n 2 3)); (3, Add_edge 1003); (4, Add_edge 1004); (4, Force_begin (1004, None));
              (5, Force_end 1004); (5, Update_edge 1004); (6, Force_end 1002); (6, Update_edge 1002);
            ]));
  test "history: Fumola's test_poke_events" (fun () ->
      Adapton.set_mode History;
      let c = Adapton.cell_at (Symbol.nat 7) in
      poke c 1;
      poke c 1;
      poke c 2;
      check "events" (events () = History.[ (1, Poke_node (n 7 1)); (3, Poke_node (n 7 3)) ]));
  test "history: Fumola's test_poke_signals, and the repair after it" (fun () ->
      Adapton.set_mode History;
      let p = cell (Symbol.nat 7) 1 in
      let t = thunk (Symbol.nat 8) read p in
      check "1" (force t = 1);
      poke p 2;
      check "events"
        (events ()
        = History.
            [
              (1, Add_node (n 7 1)); (1, Add_edge 1001); (2, Add_node (n 8 2)); (2, Add_edge 1002); (3, Add_edge 1003);
              (3, Force_begin (1003, None)); (4, Add_edge 1004); (5, Force_end 1003); (5, Update_edge 1003);
              (6, Poke_node (n 7 6)); (6, Signaling_begin (n 7 6)); (6, Edge_signaled 1004); (6, Edge_signaled 1003);
              (6, Signaling_end (n 7 6));
            ]);
      check "2" (force t = 2);
      check "re-evaluated" (Stdlib.List.mem (History.Repair_end (n 8 2, Reevaluated)) (Stdlib.List.map snd (events ()))));
  test "performance mode keeps no history" (fun () ->
      Adapton.set_mode Performance;
      let p = cell (Symbol.nat 7) 1 in
      ignore (force (thunk (Symbol.nat 8) read p));
      let h = Adapton.history () in
      check "empty" (h.events = [] && h.nodes = [] && h.edges = []));
  test "the JSON has the three parts" (fun () ->
      Adapton.set_mode History;
      let p = cell (Symbol.nat 7) 1 in
      ignore (force (thunk (Symbol.nat 8) read p));
      let j = History.to_json (Adapton.history ()) in
      let has k = try ignore (Str.search_forward (Str.regexp_string k) j 0); true with Not_found -> false in
      Stdlib.List.iter (fun k -> check k (has k)) [ "\"events\""; "\"nodes\""; "\"edges\""; "\"type\": \"addNode\""; "\"metaTimes\": [3, 5]" ]);
  Adapton.set_mode env_mode

(* ---- projections: an edge that depends on part of a value *)

type point = { x : int; y : int }

let px c = 10 * (get_at c [ Proj.field 0 ] : int)
let tfst t = (force_at t [ Proj.field 0 ] : int)
let pair c = (get c : int * int)
let elem c = (get_at c [ Proj.index 2 ] : string)
let lookup c = (get_at c [ Proj.key "b" ] : int option)
let both c = (get_at c [ Proj.pick [ [ Proj.field 0 ]; [ Proj.field 1; Proj.field 0 ] ] ] : int * int)

let () =
  test "a projected get: a change to another field signals nothing" (fun () ->
      Adapton.set_mode perf_mode;
      reset_stats ();
      let c = cell (sym "p") { x = 1; y = 2 } in
      let t = thunk (sym "px") px c in
      check "first" (force t = 10);
      put c { x = 1; y = 99 };
      check "same" (force t = 10);
      check "not re-run" ((stats ()).reevaluations = 0);
      put c { x = 3; y = 99 };
      check "changed" (force t = 30);
      check "re-run once" ((stats ()).reevaluations = 1));
  test "a projected force: a repair stops where the part is unchanged" (fun () ->
      reset ();
      reset_stats ();
      let c = cell (sym "c") (1, 2) in
      let p = thunk (sym "pair") pair c in
      let f = thunk (sym "fst") tfst p in
      check "first" (force f = 1);
      put c (1, 5);
      check "same" (force f = 1);
      check "pair re-ran, fst did not" ((stats ()).reevaluations = 1));
  test "projections by index, by key, and several at once" (fun () ->
      reset ();
      reset_stats ();
      let a = cell (sym "a") [| "p"; "q"; "r" |] in
      let ta = thunk (sym "elem") elem a in
      let l = cell (sym "l") [ ("a", 1); ("b", 2) ] in
      let tl = thunk (sym "lookup") lookup l in
      let n = cell (sym "n") (1, (2, 3), 4) in
      let tn = thunk (sym "both") both n in
      check "first" (force ta = "r" && force tl = Some 2 && force tn = (1, 2));
      put a [| "x"; "y"; "r" |];
      put l [ ("a", 7); ("b", 2) ];
      put n (1, (2, 9), 8);
      check "same" (force ta = "r" && force tl = Some 2 && force tn = (1, 2));
      check "none re-ran" ((stats ()).reevaluations = 0);
      put l [ ("a", 7) ];
      check "gone" (force tl = None);
      check "one re-ran" ((stats ()).reevaluations = 1));
  test "history: a projected edge writes its projection; others are as before" (fun () ->
      Adapton.set_mode History;
      let c = cell (sym "p") { x = 1; y = 2 } in
      ignore (force (thunk (sym "px") px c));
      let j = History.to_json (Adapton.history ()) in
      let count k = Stdlib.List.length (Str.split_delim (Str.regexp_string k) j) - 1 in
      check "the get's projection" (count "\"projection\": \".0\"" >= 1);
      check "the force has none" (count "\"projection\"" = count "\"projection\": \".0\"");
      Adapton.set_mode perf_mode)

(* ---- hash tries *)

module H = Hash_trie
module SMap = Map.Make (Symbol)

let key i = Symbol.text (Printf.sprintf "k%d" i)

let () =
  test "sharing trie paths preserves version names across the cache boundary" (fun () ->
      let arg (s : Symbol.t) = match s.kind with Symbol.Call (_, p) -> p | _ -> failwith "call" in
      let name = sym "version" in
      let path = H.path_of (key 1) 9 in
      let a = H.node_name name path and b = H.node_name (sym "next") path in
      check "same path symbol" (arg a == arg b);
      check "distinct version names" (not (Symbol.equal a b));
      for depth = 0 to 30 do
        let path = H.path_of (key 2) depth in
        check "unchanged node name" (Symbol.equal (H.node_name name path) (Symbol.call name (sym path)))
      done);
  test "a hash trie agrees with Map over versions of adds and removes" (fun () ->
      Adapton.set_mode perf_mode;
      let st = Stdlib.Random.State.make [| 7 |] in
      let universe = 300 in
      let depth = H.depth_for 150 in
      let m = ref (H.empty ~name:(sym "m") ~depth) and r = ref SMap.empty in
      for v = 1 to 600 do
        let k = key (Stdlib.Random.State.int st universe) in
        let name = Symbol.call (sym "v") (Symbol.nat v) in
        if Stdlib.Random.State.int st 4 = 0 then (
          m := H.remove !m ~name k;
          r := SMap.remove k !r)
        else (
          m := H.add !m ~name k v;
          r := SMap.add k v !r);
        if v mod 50 = 0 then begin
          for i = 0 to universe - 1 do
            check "find" (H.find !m (key i) = SMap.find_opt (key i) !r)
          done;
          check "size" (H.size !m = SMap.cardinal !r);
          let sorted l = Stdlib.List.sort (fun (a, _) (b, _) -> Symbol.compare a b) l in
          check "bindings" (sorted (H.bindings !m) = SMap.bindings !r)
        end
      done);
  test "a hash trie's shape is its keys', whatever the order" (fun () ->
      reset ();
      let ks = Stdlib.List.init 100 key in
      let build tag ks =
        Stdlib.List.fold_left
          (fun m k -> H.add m ~name:(Symbol.call (sym tag) k) k (Symbol.to_string k))
          (H.empty ~name:(sym tag) ~depth:5) ks
      in
      check "same bindings, same order" (H.bindings (build "a" ks) = H.bindings (build "b" (Stdlib.List.rev ks))));
  test "a hash trie's depth: chosen from the size, kept within its band" (fun () ->
      let d = H.depth_for 1000 in
      check "two a leaf at most" (1000 <= 2 * (1 lsl d) && 1000 > 1 lsl d);
      check "a few more or fewer: kept" (H.depth_for ~current:d 1100 = d && H.depth_for ~current:d 600 = d);
      check "far more: deeper" (H.depth_for ~current:d 100_000 > d);
      check "far fewer: shallower" (H.depth_for ~current:d 10 < d));
  test "no operation shortens a path" (fun () ->
      reset ();
      let depth = 6 in
      let m = Stdlib.List.fold_left (fun m i -> H.add m ~name:(Symbol.call (sym "v") (key i)) (key i) i)
          (H.empty ~name:(sym "m") ~depth) (Stdlib.List.init 40 Fun.id) in
      let keep_one k _ = Symbol.equal k (key 7) in
      let m' = H.filter m ~name:(sym "f") keep_one in
      let m'' = H.remove m' ~name:(sym "r") (key 7) in
      (* the levels on k's path to its leaf: a branch at each, then a leaf at the full depth *)
      let rec levels node k i = match get node with H.Leaf _ -> i | H.Branch (_, l, r) -> levels (if H.bit k i = 0 then l else r) k (i + 1) in
      check "filtered" (H.find m' (key 7) = Some 7 && H.find m' (key 8) = None);
      check "every path full length after filter and remove"
        (Stdlib.List.for_all (fun m -> Stdlib.List.for_all (fun i -> levels m.H.root (key i) 0 = depth) [ 7; 8; 30 ]) [ m'; m'' ]);
      check "removed" (H.find m'' (key 7) = None && H.bindings m'' = []);
      check "sizes" (H.size m = 40 && H.size m' = 1 && H.size m'' = 0));
  test "a hash trie's size: read in one get, its readers signaled only when it changes" (fun () ->
      reset ();
      let sized = ref 0 in
      let size_of m = incr sized; H.size m in
      let base = Stdlib.List.fold_left (fun m i -> H.add m ~name:(Symbol.call (sym "v") (key i)) (key i) i)
          (H.empty ~name:(sym "m") ~depth:4) (Stdlib.List.init 20 Fun.id) in
      (* the last version, made again under its own name, then read by a thunk *)
      let last k v = H.add base ~name:(sym "last") k v in
      let m = last (key 3) 300 in
      check "20" (memo (sym "size") size_of m = 20 && !sized = 1);
      ignore (last (key 3) 301);
      check "a value changed: the size's reader is not re-run" (memo (sym "size") size_of m = 20 && !sized = 1);
      ignore (last (key 99) 1);
      check "a key added: it is" (memo (sym "size") size_of m = 21 && !sized = 2))

(* An edit beside a key signals its lookups nothing: a chain of versions, one key each, every key looked up in the
   last; one value changed, and only that key's lookup re-runs. *)
let found = ref 0
let look (m, k) = incr found; H.find m k

let () =
  test "a hash trie: changing one value re-runs that key's lookups alone" (fun () ->
      reset ();
      let n = 400 in
      let depth = H.depth_for n in
      let build changed =
        let m = ref (H.empty ~name:(sym "m") ~depth) in
        for i = 0 to n - 1 do
          m := H.add !m ~name:(Symbol.call (sym "v") (key i)) (key i) (if i = changed then -i else i)
        done;
        !m
      in
      let looks m = Array.init n (fun i -> memo (Symbol.call (sym "look") (key i)) look (m, key i)) in
      let before = looks (build (-1)) in
      found := 0;
      reset_stats ();
      let after = looks (build 123) in
      check "the changed value" (after.(123) = Some (-123));
      check "the rest" (Array.for_all Fun.id (Array.mapi (fun i v -> i = 123 || v = before.(i)) after));
      check "one lookup re-ran" (!found = 1))

(* Report 98's statics experiment, in miniature: a program of n pairs of definitions, a_i = a literal and
   b_i = a_i + b_(i-1), each checked in the context so far; the context a hash trie, or an association list passed
   whole. Changing a_k's type re-checks a_k and b_k with the trie, and everything from a_k on with the list. *)
type ty = TInt | TFloat
type expr = Int of int | Float of float | Plus of Symbol.t * Symbol.t

let checked = ref 0

let check_trie ((ctx, e) : ty H.t * expr) =
  incr checked;
  match e with
  | Int _ -> TInt
  | Float _ -> TFloat
  | Plus (a, b) -> ignore (H.find ctx a, H.find ctx b); TInt (* (an error at a non-Int operand, kept local) *)

let check_list ((ctx, e) : (Symbol.t * ty) Stdlib.List.t * expr) =
  incr checked;
  match e with
  | Int _ -> TInt
  | Float _ -> TFloat
  | Plus (a, b) -> ignore (Stdlib.List.assoc_opt a ctx, Stdlib.List.assoc_opt b ctx); TInt

let program n edit =
  Stdlib.List.concat
    (Stdlib.List.init n (fun i ->
         let a = Symbol.text (Printf.sprintf "a%d" i) and b = Symbol.text (Printf.sprintf "b%d" i) in
         let prev = if i = 0 then Symbol.text "zero" else Symbol.text (Printf.sprintf "b%d" (i - 1)) in
         let lit = match edit with Some (k, e) when k = i -> e | _ -> Int i in
         [ (a, lit); (b, Plus (a, prev)) ]))

let run_trie defs =
  let depth = H.depth_for (Stdlib.List.length defs) in
  ignore
    (Stdlib.List.fold_left
       (fun ctx (x, e) ->
         let t = memo (Symbol.call (sym "check") x) check_trie (ctx, e) in
         H.add ctx ~name:(Symbol.call (sym "ctx") x) x t)
       (H.empty ~name:(sym "ctx") ~depth) defs)

let run_list defs =
  ignore
    (Stdlib.List.fold_left
       (fun ctx (x, e) -> (x, memo (Symbol.call (sym "check-list") x) check_list (ctx, e)) :: ctx)
       [] defs)

let () =
  test "statics in miniature: a type change re-checks its users alone with the trie" (fun () ->
      Stdlib.List.iter
        (fun n ->
          Stdlib.List.iter
            (fun (kind, k, e) ->
              let count run =
                reset ();
                run (program n None);
                checked := 0;
                let t0 = Unix.gettimeofday () in
                run (program n (Some (k, e)));
                (!checked, (Unix.gettimeofday () -. t0) *. 1000.)
              in
              let tc, tms = count run_trie and lc, lms = count run_list in
              Printf.printf "      %d definitions, %s edit at a%d: trie re-checks %d (%.2f ms), list %d (%.2f ms)\n%!"
                (2 * n) kind k tc tms lc lms;
              match kind with
              | "same-type" -> check "same type: one each" (tc = 1 && lc = 1)
              | _ -> check "new type: a_k and b_k with the trie, all after with the list" (tc = 2 && lc = 2 * (n - k)))
            [ ("same-type", 0, Int 1000); ("new-type", 0, Float 1.5); ("new-type", n / 2, Float 1.5) ])
        [ 50; 200 ])

(* ---- loops as level trees *)

let stepped = ref 0
let add_step before _ x = incr stepped; get before + x
let parity_step before _ x = incr stepped; (get before + x) land 1

let () =
  test "a loop: running sums, one step changed, repaired along its paths" (fun () ->
      Adapton.set_mode perf_mode;
      reset ();
      let n = 2000 in
      let items = Array.init n (fun i -> (Symbol.text (Printf.sprintf "s%d" i), i)) in
      let lp = Loop.make ~name:(sym "sums") items ~init:0 add_step in
      check "first" (Loop.run lp = n * (n - 1) / 2);
      stepped := 0;
      reset_stats ();
      Loop.replace lp 1500 0;
      check "repaired" (Loop.run lp = (n * (n - 1) / 2) - 1500);
      check "every step after it re-ran, none before" (!stepped = n - 1500);
      check "the tree's own repairs are few"
        ((stats ()).reevaluations - !stepped < 80));
  test "a chunked loop (k = 3): the same sums, fewer thunks, the edited chunk re-run whole" (fun () ->
      reset ();
      let n = 2000 in
      let items = Array.init n (fun i -> (Symbol.text (Printf.sprintf "s%d" i), i)) in
      let lp = Loop.make ~name:(sym "chunky") ~k:3 items ~init:0 add_step in
      check "first" (Loop.run lp = n * (n - 1) / 2);
      check "about n / 8 chunks" (Loop.chunk_count lp > n / 20 && Loop.chunk_count lp < n / 4);
      stepped := 0;
      Loop.replace lp 1500 0;
      check "repaired" (Loop.run lp = (n * (n - 1) / 2) - 1500);
      check "the edited chunk from its start, and every step after"
        (!stepped >= n - 1500 && !stepped < n - 1500 + 200));
  test "a loop: a step whose value is unchanged stops the repair" (fun () ->
      reset ();
      let n = 2000 in
      let items = Array.init n (fun i -> (Symbol.text (Printf.sprintf "s%d" i), i)) in
      let lp = Loop.make ~name:(sym "parity") items ~init:0 parity_step in
      let before = Loop.run lp in
      stepped := 0;
      reset_stats ();
      Loop.replace lp 700 702;
      check "same" (Loop.run lp = before);
      check "only that step re-ran" (!stepped = 1);
      check "and a path of the tree" ((stats ()).reevaluations < 60))

(* ---- the list-tree incremental isomorphism: list -> chunked level tree -> list, edits on either side *)

let lt_space = Symbol.text "inputTree"
let lt_in_tree (k, head) = within_space lt_space (fun () -> List_tree.from_list k head)
let lt_out_a t = within_space (Symbol.text "outputTree") (fun () -> List_tree.out_tree (force t))
let lt_out_b root = within_space (Symbol.text "outputTree") (fun () -> List_tree.out_tree (get root))
let lt_le (a : int) b = a <= b
let lt_sort_a (k, t) = within_space (Symbol.text "outputTree") (fun () -> List_tree.sort_tree k lt_le (force t))
let lt_sort_b (k, root) = within_space (Symbol.text "outputTree") (fun () -> List_tree.sort_tree k lt_le (get root))
let show_int = string_of_int

(* one run: n elements chunked at k, [edits] (position, Some value to replace or None to remove), in mode A (edits on
   the list, the tree and the output repaired) or B (edits on the tree, the output repaired); after each, the tree is
   checked against a build from scratch and the output against the edited elements *)
let lt_run ?(sort = false) ~tree_edits n k seed edits =
  reset ();
  let raw = Array.map (fun (i, x) -> (Symbol.nat i, x)) (Random.generate_random_input seed n) in
  let head = within_space (Symbol.text "inputList") (fun () -> cell (Symbol.text "inputHead") (List.of_array raw)) in
  ignore (List_tree.make_nil ());
  let in_tree = thunk (Symbol.text "InTree") lt_in_tree (k, head) in
  let root = timed "inputTree" (fun () -> if tree_edits then Some (cell (Symbol.text "treeRoot") (force in_tree)) else (ignore (force in_tree); None)) in
  let out =
    match (root, sort) with
    | Some r, false -> thunk (Symbol.text "OutTree") lt_out_b r
    | None, false -> thunk (Symbol.text "OutTree") lt_out_a in_tree
    | Some r, true -> thunk (Symbol.text "OutTree") lt_sort_b (k, r)
    | None, true -> thunk (Symbol.text "OutTree") lt_sort_a (k, in_tree)
  in
  timed "outputTree" (fun () -> ignore (force out));
  let pos_tbl = Hashtbl.create n in
  Array.iteri (fun i (s, _) -> Hashtbl.replace pos_tbl s i) raw;
  let pos s = Hashtbl.find pos_tbl s in
  let alive = Array.make n true and value = Array.map snd raw in
  let prev = Array.init n (fun i -> i - 1) and next = Array.init n (fun i -> if i + 1 < n then i + 1 else -1) in
  let list_cell i = if i < 0 then head else cell_at (Symbol.call (Symbol.text "inputList") (fst raw.(i))) in
  let check_now what =
    let items = Stdlib.List.filter_map (fun i -> if alive.(i) then Some (fst raw.(i), value.(i)) else None) (Stdlib.List.init n Fun.id) in
    let items = Array.of_list items in
    let got = List_tree.peek_out_vals (force out) in
    let want = Array.map snd items in
    if sort then Array.stable_sort compare want;
    check (what ^ ": output") (got = want);
    let t = match root with Some r -> peek r | None -> peek_thunk in_tree in
    let txt = match t with Some (Some t) -> List_tree.peek_text ~show:show_int t | Some None -> "-" | None -> "?" in
    let want = List_tree.scratch_text ~show:show_int k items in
    if txt <> want then failwith (Printf.sprintf "%s: tree\n got  %s\n want %s" what txt want)
  in
  check_now "first";
  Stdlib.List.iteri
    (fun j (p, edit) ->
      if alive.(p) then begin
        let s = fst raw.(p) in
        time_begin "edit";
        (match (edit, root) with
        | None, Some r -> List_tree.remove ~pos ~space:lt_space r s
        | Some x, Some r -> List_tree.replace ~pos r s x
        | None, None -> put (list_cell prev.(p)) (get (list_cell p))
        | Some x, None -> put (list_cell prev.(p)) (Some { List.element = x; symbol = s; next = list_cell p }));
        time_end "edit";
        timed "repair" (fun () -> ignore (force out));
        (match edit with
        | None ->
            alive.(p) <- false;
            if prev.(p) >= 0 then next.(prev.(p)) <- next.(p);
            if next.(p) >= 0 then prev.(next.(p)) <- prev.(p)
        | Some x -> value.(p) <- x);
        check_now (Printf.sprintf "n %d k %d seed %d edit %d (%d %s)" n k seed j p (match edit with None -> "remove" | Some x -> string_of_int x))
      end)
    edits

let () =
  test "list-tree: tree edits and list edits each agree with a build from scratch; the merge sort on it, with a sort" (fun () ->
      let rng = Stdlib.Random.State.make [| 7 |] in
      for trial = 0 to 239 do
        let n = 1 + Stdlib.Random.State.int rng (if trial < 120 then 12 else 300) in
        let k = trial mod 4 in
        let edits =
          Stdlib.List.init (1 + Stdlib.Random.State.int rng n) (fun _ ->
              (Stdlib.Random.State.int rng n, if Stdlib.Random.State.int rng 4 = 0 then Some (Stdlib.Random.State.int rng 1000) else None))
        in
        if trial mod 6 = 0 then set_mode History;
        lt_run ~tree_edits:true n k trial edits;
        lt_run ~tree_edits:false n k trial edits;
        lt_run ~sort:true ~tree_edits:true n k trial edits;
        lt_run ~sort:true ~tree_edits:false n k trial edits;
        set_mode Performance
      done)

(* a removed edge keeps nothing alive: a thunk put again with another argument leaves its old trace's edges in their
   targets' readers (a slot with few readers is never compacted), and they must not hold the values they saw *)
let big_len ((c : int array cell), (_ : int)) = Array.length (get c)

let () =
  test "performance mode: a removed edge does not keep the value it saw alive" (fun () ->
      let history = history_mode () in
      set_mode Performance;
      let live () = Gc.full_major (); (Gc.stat ()).live_words in
      let round i =
        let c = cell (Symbol.text "big") (Array.make 10000 i) in
        check "the thunk reads the array" (force (thunk (Symbol.text "bigLen") big_len (c, i)) = 10000)
      in
      round 0;
      let before = live () in
      for i = 1 to 7 do round i done;
      let grown = live () - before in
      if history then set_mode History else reset ();
      check (Printf.sprintf "seven replaced arrays of 10,000 words: the live heap grew by %d words" grown) (grown < 20000))

module W = H.Wide

let () =
  test "wide hash tries preserve versions, order, size, misses and filters" (fun () ->
    let keys = Array.init 48 key in
    Stdlib.List.iter (fun layout ->
      Stdlib.List.iter (fun depth ->
        reset ();
        let a = ref (W.empty ~name:(sym "wide") ~layout ~depth) in
        let b = ref (H.empty ~name:(sym "binary") ~depth) in
        let original = !a in
        for i = 0 to 79 do
          let k = keys.(i mod 48) in
          let w = Symbol.call (sym "w") (key i) in
          let v = Symbol.call (sym "b") (key i) in
          if i > 47 && i mod 3 = 0 then (
            a := W.remove !a ~name:w k;
            b := H.remove !b ~name:v k)
          else (
            a := W.add !a ~name:w k i;
            b := H.add_root !b ~name:v k i)
        done;
        let kept _ i = i mod 2 = 0 in
        let f = W.filter !a ~name:(sym "kept") kept in
        let matches = H.bindings !b in
        check "all bindings" (W.bindings !a = matches && W.size !a = H.size !b);
        check "original" (W.size original = 0 && W.bindings original = []);
        check "filtered" (W.bindings f = Stdlib.List.filter (fun (k,v) -> kept k v) matches);
        check "cardinality" (W.size f = Stdlib.List.length (W.bindings f));
        Array.iter (fun k -> check "lookup" (W.find !a k = H.find !b k)) keys;
        check "missing" (W.find !a (key 99) = None))
        [0; 2; 7])
      [W.Fixed 1; W.Fixed 3; W.Fixed 6; W.Fixed 8; W.Program 5000; W.Local keys]);
  test "projected reads repair across add, replace and removal under a stable name" (fun () ->
    reset ();
    let layout = W.Local (Array.init 50 key) in
    let empty = W.empty ~name:(sym "wide") ~layout ~depth:7 in
    let name = sym "publish" in
    let read m = W.find m (key 1), W.size m in
    let demand m = memo (sym "read") read m in
    check "other" (demand (W.add empty ~name (key 0) 3) = (None,1));
    check "found" (demand (W.add empty ~name (key 1) 4) = (Some 4,1));
    check "replaced" (demand (W.add empty ~name (key 1) 5) = (Some 5,1));
    check "removed" (demand (W.remove empty ~name (key 1)) = (None,0)))

let () =
  test "a quiet sibling has a bounded reader list" (fun () ->
      set_mode Performance;
      let x = cell (sym "x") 0 and y = cell (sym "y") 0 in
      let total = thunk (sym "sum") add (x, y) in
      let root = thunk (sym "root") twice total in
      check "initial demand" (force root = 0);
      for i = 1 to 100 do
        put x (i mod 2);
        check "repair" (force root = 2 * (i mod 2));
        check "only internal edges" (graph_size () = (4, 3));
        (* Compaction allows a small number of inactive slots. *)
        ST.iter (fun (s : slot) -> check "bounded readers" (s.nreaders <= 10)) !g.slots
      done;
      put y 7;
      check "quiet sibling still signals" (force root = 14);
      set_mode env_mode)

let () =
  test "Reduction orders inputs and repairs only affected paths" (fun () ->
    reset ();
    let leaves = ref 0 and merges = ref 0 in
    let leaf c = incr leaves; String.lowercase_ascii (get c) in
    let combine l r = incr merges; l ^ r in
    let cells = Array.init 5 (fun i -> cell (Symbol.nat i) (String.make 1 (Char.chr (97+i)))) in
    let items = Array.mapi (fun i c -> Symbol.nat i, c) cells in
    let plan = Reduction.make ~name:(sym "ordered") ~empty:"empty" ~leaf ~combine items in
    let expect value l m =
      check "ordered result" (Reduction.run plan = value);
      check "leaf count" (!leaves = l);
      check "merge count" (!merges = m);
      leaves := 0; merges := 0
    in
    check "lazy" (!leaves = 0 && !merges = 0);
    expect "abcde" 5 4;
    expect "abcde" 0 0;
    put cells.(0) "x"; expect "xbcde" 1 2;
    put cells.(0) "X"; expect "xbcde" 1 0;
    put cells.(2) "z"; expect "xbzde" 1 2;
    put cells.(4) "y"; expect "xbzdy" 1 3;
    put cells.(0) "a"; put cells.(4) "e"; expect "abzde" 2 4);
  test "Reduction handles empty and singleton inputs and rejects duplicate names" (fun () ->
    reset ();
    let plan name items =
      Reduction.make ~name:(sym name) ~empty:42 ~leaf:succ ~combine:(+) items
    in
    check "empty" (Reduction.run (plan "zero" [||]) = 42);
    check "one" (Reduction.run (plan "one" [|sym "x", 2|]) = 3);
    check "duplicate" (match plan "bad" [|sym "x", 2; sym "x", 4|] with
      | exception Invalid_argument _ -> true
      | _ -> false))

let () =
  test "Reduction and Level_tree.reduce_up agree but cache different units" (fun () ->
    reset ();
    let x = cell (sym "input-x") "a" and y = cell (sym "input-y") "b" in
    let count_plan = ref 0 and count_tree = ref 0 in
    let leaf calls c = incr calls; get c in
    let plan = Reduction.make ~name:(sym "comparison") ~empty:""
        ~leaf:(leaf count_plan) ~combine:(^) [|sym "x", x; sym "y", y|] in
    let symbol = sym "gap" in
    let left = Lt.leaf_of (sym "left") x and right = Lt.leaf_of (sym "right") y in
    let input = Lt.Binary {symbol; level=Symbol.level symbol; left; right} in
    let element _ c = leaf count_tree c and join _ l r = l ^ r in
    let expect result l t =
      check "reduction" (Reduction.run plan = result);
      check "level tree" (Lt.reduce_up input "" element join = result);
      check "leaf visits" (!count_plan = l && !count_tree = t);
      count_plan := 0; count_tree := 0
    in
    expect "ab" 2 2;
    expect "ab" 0 0;
    put x "z"; expect "zb" 1 2)

let () =
  test "Reduction isolates plans, supports multiple readers and changes leaf dependencies" (fun () ->
    reset ();
    let choose = cell (sym "switch") true in
    let x = cell (sym "a") 3 and y = cell (sym "b") 7 in
    let visits = ref [] in
    let leaf i =
      visits := i :: !visits;
      if i = 0 then get (if get choose then x else y) else i
    in
    let items = Array.init 3 (fun i -> Symbol.nat i, i) in
    let make name combine = Reduction.make ~name:(sym name) ~empty:0 ~leaf ~combine items in
    let sum = make "sum" (+) and product = make "product" ( * ) in
    let reader name = thunk (sym name) Reduction.run sum in
    let a = reader "reader-a" and b = reader "reader-b" in
    check "initial sum" (force a = 6 && force b = 6);
    check "left first, shared" (Stdlib.List.rev !visits = [0;1;2]);
    check "same labels in another plan" (Reduction.run product = 6);
    put choose false;
    visits := [];
    check "both readers repair" (force b = 10 && force a = 10 && !visits = [0]);
    put x 20;
    visits := [];
    check "obsolete dependency" (force a = 10 && !visits = []);
    put y 11;
    check "new dependency" (force a = 14 && force b = 14 && Reduction.run product = 22));
  test "Reduction agrees with fresh sums through edits and undo in every mode" (fun () ->
    Stdlib.List.iter (fun mode ->
      set_mode mode;
      let xs = Array.init 17 Fun.id in
      let items = Array.mapi (fun i v -> Symbol.nat i, cell (Symbol.nat i) v) xs in
      let plan = Reduction.make ~name:(sym "sum") ~empty:0 ~leaf:get ~combine:(+) items in
      let demand () = check "sum" (Reduction.run plan = Array.fold_left (+) 0 xs) in
      let edit i value =
        xs.(i) <- value;
        put (snd items.(i)) value;
        demand ()
      in
      demand ();
      for i = 0 to 16 do edit i (100 - i) done;
      for i = 16 downto 0 do edit i i done;
      demand ()
    ) [Timing; Performance; History];
    set_mode env_mode)

let () =
  if !failures > 0 then (
    Printf.printf "%d failed\n" !failures;
    exit 1)
