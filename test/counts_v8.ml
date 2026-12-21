open Adapton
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
  (* Compare actual values, including an equal result under a new version. *)
  let prev = ref None in
  let checkpoint expected new_versions =
    Adapton.checkpoint u;
    if mode = History then begin
      let h = history () and counts = count_vector_v8 () in
      let values = Option.get (peek c), Option.get (peek_thunk t), Option.get (peek_thunk u) in
      let versions = version (cell_name c), version (thunk_name t), version (thunk_name u) in
      assert (values = expected);
      (match !prev, versions with
       | Some (a,b,d), (x,y,z) -> assert ((a<>x,b<>y,d<>z) = new_versions)
       | None, _ -> ());
      prev := Some versions;
      assert (history () = h && count_vector_v8 () = counts)
    end
  in
  assert (force u = 0);
  checkpoint (0,0,0) (true,true,true);
  let init = snapshot () in
  put c 2;
  let edit = snapshot () in
  assert (force u = 0);
  checkpoint (2,0,0) (true,true,false);
  let repair = snapshot () in
  assert (force u = 0);
  checkpoint (2,0,0) (false,false,false);
  let hit = snapshot () in
  put c 3;
  assert (force u = 1);
  checkpoint (3,1,1) (true,true,true);
  let change = snapshot () in
  put c 4; put c 3;
  assert (force u = 1);
  checkpoint (3,1,1) (true,false,false);
  let restore = snapshot () in
  let h = history () in
  assert (Stdlib.List.length h.checkpoints = (if mode = History then 5 else 0));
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
  Stdlib.List.iter (fun v -> Array.iter (Printf.printf "%d ") v; print_newline ()) p
