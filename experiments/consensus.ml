(* The experiment in adapton-ml (history mode): the same steps the Fumola and Rust drivers take, in the same order.
   Prints one line per force of the output ("OUT [..]", the sorted output's values) and writes the history, in
   Fumola's IntoJSON shape, to the file named.

     consensus.exe NAME N K STICKY_ABOVE SEED p,q,... history.json     (tools/run.py reads experiments.json)

     consensus.exe bench N K STICKY_ABOVE SEED p,q,...
         Performance mode, no history: the same steps, timed. One JSON line for the first run (building the input and
         forcing the whole sorted output) and one per removal (the removal, then the output forced again), as the Rust
         driver's bench prints. The time ends at the output tree (its cells all made); reading its values back out,
         for the length printed as a check, is not timed. *)

open Adapton
module Lt = Level_tree

let nat_le (a : int) b = a <= b
let out_body sorted = within_space (Symbol.text "outputTree") (fun () -> Lt.chunk_stream_tree (force sorted))
let print_out t = print_endline ("OUT [" ^ String.concat ", " (Array.to_list (Array.map string_of_int (Lt.chunk_tree_vals t))) ^ "]")

let bench a =
  let i j = int_of_string a.(j) in
  let n, k, s, seed = (i 2, i 3, i 4, i 5) in
  let removals = Stdlib.List.filter_map int_of_string_opt (String.split_on_char ',' a.(6)) in
  set_mode Performance;
  let us t0 = int_of_float ((Unix.gettimeofday () -. t0) *. 1e6) in
  let t0 = Unix.gettimeofday () in
  Lt.set_sticky_level (k + s);
  let raw = Array.map (fun (i, x) -> (Symbol.nat i, x)) (Random.generate_random_input seed n) in
  let chunks = Lt.chunk_input (Lt.sticky_input raw) k in
  let head = within_space (Symbol.text "inputList") (fun () -> cell (Symbol.text "inputHead") (List.of_array chunks)) in
  let sorted = within_space (Symbol.text "mergeSort") (fun () -> Lt.balanced_chunk_sort_by head k nat_le) in
  let out_tree = thunk (Symbol.text "OutTree") out_body sorted in
  let t = force out_tree in
  let first = us t0 in
  Printf.printf "{\"exp\": \"mergesort\", \"n\": %d, \"k\": %d, \"step\": \"first\", \"us\": %d, \"len\": %d}\n%!" n k first
    (Array.length (Lt.chunk_tree_vals t));
  Stdlib.List.iteri
    (fun j p ->
      let t0 = Unix.gettimeofday () in
      Lt.chunk_remove head (Lt.sticky_symbol (fst raw.(p)));
      let t = force out_tree in
      let r = us t0 in
      Printf.printf "{\"exp\": \"mergesort\", \"n\": %d, \"k\": %d, \"step\": \"remove %d\", \"pos\": %d, \"us\": %d, \"len\": %d}\n%!" n k j p r
        (Array.length (Lt.chunk_tree_vals t)))
    removals

let () =
  let a = Sys.argv in
  if a.(1) = "bench" then (bench a; exit 0);
  let i j = int_of_string a.(j) in
  let n, k, s, seed = (i 2, i 3, i 4, i 5) in
  let removals = Stdlib.List.filter_map int_of_string_opt (String.split_on_char ',' a.(6)) in
  set_mode History;
  Lt.set_sticky_level (k + s);
  let raw = Array.map (fun (i, x) -> (Symbol.nat i, x)) (Random.generate_random_input seed n) in
  let chunks = Lt.chunk_input (Lt.sticky_input raw) k in
  let head = within_space (Symbol.text "inputList") (fun () -> cell (Symbol.text "inputHead") (List.of_array chunks)) in
  let sorted = within_space (Symbol.text "mergeSort") (fun () -> Lt.balanced_chunk_sort_by head k nat_le) in
  let out_tree = thunk (Symbol.text "OutTree") out_body sorted in
  print_out (force out_tree);
  Stdlib.List.iter
    (fun p ->
      Lt.chunk_remove head (Lt.sticky_symbol (fst raw.(p)));
      print_out (force out_tree))
    removals;
  let oc = open_out a.(7) in
  output_string oc (History.to_json (history ()));
  close_out oc
