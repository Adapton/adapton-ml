  (* The driver owns these nodes from construction through the last batch.
     No history, scratch copies, concurrent graphs or replacement by name. *)
  if not (observing ()) then failwith "requires a top-level fast-mode plan";
  let make (type a) id (f : a -> int) (x : a) =
    let name = Symbol.nat id in
    let body = { f = Obj.repr f; arg = Obj.repr x } in
    let node = N_thunk { body; space = !e.space; result = None;
                         result_meta = 0; trace = [||] } in
    (* allocate *)
  in
  let force s : int =
    let v = force_slot s (thunk_of s) in
    if !counting then st.forces <- st.forces + 1;
    Obj.obj v
  in
