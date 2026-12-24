(* The list-tree experiment in adapton-ml: the list-tree incremental isomorphism (adapton-ml's List_tree), the merge
   sort's treeFromList preparation step. A list of named cells becomes a chunked level tree by a DCG; the tree is reduced to a chunk stream
   (reduceUp, each node lazily appending its left stream to its right one); the stream becomes the output level tree,
   as the merge sort's sorted stream does. Then edits to one element at a time, each repaired.

   Two ways to edit, one experiment each:
     - list: the edits go to the input list: the cell before the element is put, found by the driver's own record of
       the list's order (no walk); the DCG repairs the tree and then the output.
     - tree: the input list is only read once, to build the tree; the edits go to the tree (List_tree.remove and
       List_tree.replace, which descend from its root), as removing or replacing on the list and building the tree
       again from scratch would leave it; the DCG repairs the output.

   The program, in both:
     inputHead := the list (space inputList, the cell after each element named by its symbol)
     (nilChunks) := thunk { null }, the end of every stream
     InTree := thunk { within space inputTree { List_tree.from_list K (inputHead) } }
     span inputTree:  force InTree (tree: treeRoot := force InTree)
     OutTree := thunk { within space outputTree { List_tree.out_tree (force InTree, or get treeRoot) } }
     span outputTree: force OutTree
     for each edit:   span edit: the edit;  span repair: force OutTree
   The spans are part of the history (timeBegin and timeEnd events), so the standard holds where each begins and ends;
   the bench times exactly those spans, in performance mode, where no history is logged. The demand is the output
   tree; "OUT [...]" (after outputTree and after each repair) is its values, read with peek: a correctness check,
   outside the semantics.

     listtree.exe history NAME MODE N K SEED EDITS history.json      (MODE list or tree; EDITS p:remove or p:VALUE, ...)
     listtree.exe bench MODE N K SEED EDITS      (Timing mode: times, nothing counted)
     listtree.exe counts MODE N K SEED EDITS     (Performance mode: the same lines, with the engine's counts)
         Either: one JSON line for the first run (spans inputTree and outputTree) and one per edit (spans
         edit and repair), in microseconds, with the engine's counts over each line's spans: puts, gets, forces,
         misses (bodies run for want of a result), re-evaluations and reuses. MODE also sort-tree or sort-list: the
         merge sort on the list tree, with a native sort of the edited input after each step, timed alone. *)

open Adapton
module LT = List_tree

let in_space = Symbol.text "inputTree"
let in_tree (k, head) = within_space in_space (fun () -> LT.from_list k head)
let out_tree t = within_space (Symbol.text "outputTree") (fun () -> LT.out_tree (force t))
let out_tree_root root = within_space (Symbol.text "outputTree") (fun () -> LT.out_tree (get root))
let nat_le (a : int) b = a <= b
let sort_tree (k, t) = within_space (Symbol.text "outputTree") (fun () -> LT.sort_tree k nat_le (force t))
let sort_tree_root (k, root) = within_space (Symbol.text "outputTree") (fun () -> LT.sort_tree k nat_le (get root))

let parse_edits s =
  Stdlib.List.filter_map
    (fun e ->
      match String.split_on_char ':' e with
      | [ p; "remove" ] -> Some (int_of_string p, None)
      | [ p; v ] -> Some (int_of_string p, Some (int_of_string v))
      | _ -> None)
    (String.split_on_char ',' s)

(* the experiment's program; [step label pos vals] after the first run and after each edit's repair, [vals] the
   output's values by peek *)
let program ?(sort = false) ~tree_mode n k seed edits ~(step : string -> int option -> (unit -> int array) -> unit) =
  let raw = Array.map (fun (i, x) -> (Symbol.nat i, x)) (Random.generate_random_input seed n) in
  let head = within_space (Symbol.text "inputList") (fun () -> cell (Symbol.text "inputHead") (List.of_array raw)) in
  ignore (LT.make_nil ());
  let tree = thunk (Symbol.text "InTree") in_tree (k, head) in
  let root =
    timed "inputTree" (fun () ->
        if tree_mode then Some (cell (Symbol.text "treeRoot") (force tree))
        else (
          ignore (force tree);
          None))
  in
  let out =
    match (root, sort) with
    | Some r, false -> thunk (Symbol.text "OutTree") out_tree_root r
    | None, false -> thunk (Symbol.text "OutTree") out_tree tree
    | Some r, true -> thunk (Symbol.text "OutTree") sort_tree_root (k, r)
    | None, true -> thunk (Symbol.text "OutTree") sort_tree (k, tree)
  in
  timed "outputTree" (fun () -> ignore (force out));
  let vals () = match peek_thunk out with Some t -> LT.peek_out_vals t | None -> [||] in
  step "first" None vals;
  (* the driver's record of the list, made outside every span: each position's neighbours, and positions by symbol *)
  let pos_tbl = Hashtbl.create n in
  Array.iteri (fun i (s, _) -> Hashtbl.replace pos_tbl s i) raw;
  let pos s = Hashtbl.find pos_tbl s in
  let prev = Array.init n (fun i -> i - 1) and next = Array.init n (fun i -> if i + 1 < n then i + 1 else -1) in
  let list_cell i = if i < 0 then head else cell_at (Symbol.call (Symbol.text "inputList") (fst raw.(i))) in
  Stdlib.List.iteri
    (fun j (p, edit) ->
      let s = fst raw.(p) in
      timed "edit" (fun () ->
          match (edit, root) with
          | None, Some r -> LT.remove ~pos ~space:in_space r s
          | Some x, Some r -> LT.replace ~pos r s x
          | None, None -> put (list_cell prev.(p)) (get (list_cell p))
          | Some x, None -> put (list_cell prev.(p)) (Some { List.element = x; symbol = s; next = list_cell p }));
      timed "repair" (fun () -> ignore (force out));
      if edit = None then begin
        if prev.(p) >= 0 then next.(prev.(p)) <- next.(p);
        if next.(p) >= 0 then prev.(next.(p)) <- prev.(p)
      end;
      step (Printf.sprintf "edit %d" j) (Some p) vals)
    edits

let print_out a = print_endline ("OUT [" ^ String.concat ", " (Array.to_list (Array.map string_of_int a)) ^ "]")

let () =
  let a = Sys.argv in
  let i j = int_of_string a.(j) in
  match a.(1) with
  | "history" ->
      let mode = a.(3) and n, k, seed = (i 4, i 5, i 6) in
      let sort = mode = "sort-tree" || mode = "sort-list" and tree_mode = mode = "tree" || mode = "sort-tree" in
      set_mode History;
      program ~sort ~tree_mode n k seed (parse_edits a.(7)) ~step:(fun _ _ v -> print_out (v ()));
      let oc = open_out a.(8) in
      output_string oc (History.to_json (history ()));
      close_out oc
  | ("bench" | "counts") as what ->
      let mode = a.(2) and n, k, seed = (i 3, i 4, i 5) in
      (* (bench: Timing mode, nothing counted, for the times; counts: Performance mode, the engine's counts, its
         times not to be compared) *)
      set_mode (if what = "bench" then Timing else Performance);
      clock := Unix.gettimeofday;
      reset_stats ();
      let sort = String.length mode > 5 && String.sub mode 0 5 = "sort-" in
      let tree_mode = mode = "tree" || mode = "sort-tree" in
      (* (the baseline: the edited input, kept by the driver outside the DCG, sorted natively with Array.stable_sort
         after each step, timed alone) *)
      let raw = Random.generate_random_input seed n in
      let alive = Array.make n true and value = Array.map snd raw in
      let edits = parse_edits a.(6) in
      let remaining = ref edits in
      let native () =
        let xs = Array.of_list (Stdlib.List.filteri (fun i _ -> alive.(i)) (Array.to_list value)) in
        let t = Unix.gettimeofday () in
        (* (Int.compare: the comparison specialized to ints, as Rust's sort is, not the polymorphic compare) *)
        Array.stable_sort Int.compare xs;
        int_of_float ((Unix.gettimeofday () -. t) *. 1e6)
      in
      program ~sort ~tree_mode n k seed edits ~step:(fun label pos v ->
          let spans = take_spans () and st = stats () in
          (match (pos, !remaining) with
          | Some _, (p, e) :: rest ->
              (match e with None -> alive.(p) <- false | Some x -> value.(p) <- x);
              remaining := rest
          | _ -> ());
          let nat = if sort then Printf.sprintf ", \"native_sort_us\": %d" (native ()) else "" in
          let len = Array.length (v ()) in
          Printf.printf "{\"exp\": \"listtree\", \"engine\": \"%s\", \"mode\": \"%s\", \"n\": %d, \"k\": %d, \"step\": \"%s\"%s, %s, \"len\": %d, \"puts\": %d, \"gets\": %d, \"forces\": %d, \"misses\": %d, \"reevals\": %d, \"reuses\": %d%s}\n%!"
            (if what = "bench" then "timing" else "counting") mode n k label
            (match pos with Some p -> Printf.sprintf ", \"pos\": %d" p | None -> "")
            (String.concat ", " (Stdlib.List.map (fun (l, s) -> Printf.sprintf "\"%s_us\": %d" l (int_of_float (s *. 1e6))) spans))
            len st.puts st.gets st.forces st.misses st.reevaluations st.reuses nat;
          reset_stats ())
  | _ ->
      prerr_endline "listtree.exe history NAME MODE N K SEED EDITS out.json | bench MODE N K SEED EDITS";
      exit 2
