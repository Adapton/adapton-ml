open Engine
let run mode =
  set_mode mode;
  reset_stats ();
  let snapshot () =
    let v = count_vector_v8 () in
    reset_stats ();
    if mode = Timing then assert (Array.for_all ((=) 0) v);
    v
  in
  let c = cell (Symbol.text "input") 0 in
  let t = thunk (Symbol.text "parity") (fun c -> get c mod 2) c in
  let u = thunk (Symbol.text "outer") (fun t -> force t) t in
  assert (force u = 0);
  let init = snapshot () in
  put c 2;
  let edit = snapshot () in
  assert (force u = 0);
  let repair = snapshot () in
  assert (force u = 0);
  let hit = snapshot () in
  put c 3;
  assert (force u = 1);
  let change = snapshot () in
  put c 4; put c 3;
  assert (force u = 1);
  let restore = snapshot () in
  let h = history () in
  if mode <> History then assert (h.events=[] && h.nodes=[] && h.edges=[]) else assert (h.events<>[]);
  [init;edit;repair;hit;change;restore]
let () =
  ignore (run Timing);
  let p = run Performance in
  assert (p = run History);
  assert (p = [
    [|3;1;2;2;0;0;0;0;0;0|];
    [|1;0;0;0;0;0;2;0;0;0|];
    [|0;1;1;0;1;1;0;1;1;2|];
    [|0;0;1;0;0;1;0;0;0;0|];
    [|1;1;2;0;2;1;2;0;0;2|];
    [|2;0;1;0;0;2;2;2;2;2|]
  ]);
  List.iter (fun v -> Array.iter (Printf.printf "%d ") v; print_newline ()) p
