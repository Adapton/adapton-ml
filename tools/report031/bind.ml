(* Appended to Engine only in the disposable build. This fixed-region
   experiment has one root space and no graph replacement while evaluating. *)
let bind_input (c : 'a cell) : unit -> 'a =
  let graph = !g and s = slot_find c.cell_name in
  fun () ->
    if graph != !g then get c
    else get_at_slot s c Proj.none

let bind_memo name (f:'a -> 'b) (arg:'a) : unit -> 'b =
  let graph = !g and space = !e.space in
  let id = resolve name in
  let s = slot_of id in
  fun () ->
    if graph != !g || space != !e.space then memo name f arg
    else begin
      let body = { f = Obj.repr f; arg = Obj.repr arg } in
      put_node_at s id (N_thunk {body; space; result=None; result_meta=0; trace=[||]});
      if !counting then st.puts <- st.puts + 1;
      let v = force_slot s (thunk_of s) in
      if !counting then st.forces <- st.forces + 1;
      Obj.obj v
    end
