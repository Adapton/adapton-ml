open Engine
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
