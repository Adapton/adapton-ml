open Adapton
let () =
  set_mode Performance;
  let x = cell (Symbol.text "input") 2 in
  let key = Symbol.text "child" in
  let child k = get x mod k in
  let executions = ref 0 in
  let parent () = incr executions; memo key child 2 in
  let root = thunk (Symbol.text "parent") parent () in
  assert (force root = 0);
  put x 4;
  assert (force root = 0 && !executions = 1);
  put x 5;
  assert (force root = 1 && !executions = 2);
  (* A different allocation giving the same result must still invalidate. *)
  ignore (thunk key (fun () -> 1) ());
  assert (force root = 1 && !executions = 3);
  put x 6;
  assert (force root = 0 && !executions = 4);
  let _,edges = graph_size () in
  Printf.printf "edges=%d executions=%d\n" edges !executions

(* An equal put can leave a physically distinct node installed. Both the
   fast path and a restored equivalent definition must preserve cutoff. *)
let () =
  set_mode Performance;
  let key = Symbol.text "equal-child" in
  let x = cell (Symbol.text "equal-input") 0 in
  let calls = ref 0 in
  let child a = get x mod a.(0) in
  let arg () = Array.make 2 2 in
  ignore (thunk key child (arg ()));
  let run () = incr calls; memo key child (arg ()) in
  let root = thunk (Symbol.text "equal-parent") run () in
  assert (force root = 0);
  put x 2;
  assert (force root = 0 && !calls = 1);
  ignore (thunk key child [| 1; 2 |]);
  ignore (thunk key child (arg ()));
  assert (force root = 0 && !calls = 1);
  put x 3;
  assert (force root = 1 && !calls = 2);
  ignore (thunk key child [| 4; 2 |]);
  assert (force root = 1 && !calls = 3)
