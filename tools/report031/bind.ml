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

(* Only for the fixed matrix children. The closure and immutable rectangle
   never change. Keep an allocation witness separate from the live result. *)
let bind_fixed name (f:'a -> 'b) (arg:'a) : unit -> 'b =
  let graph = !g and space = !e.space in
  let id = resolve name in
  let s = slot_of id in
  let body = { f = Obj.repr f; arg = Obj.repr arg } in
  let fresh () = N_thunk {body; space; result=None; result_meta=0; trace=[||]} in
  let witness = Put (fresh ()) in
  fun () ->
    if graph != !g || space != !e.space then memo name f arg
    else begin
      (match s.node with
       | N_thunk t when t.body == body && t.space == space ->
           (* Matched puts still advance time and participate in signaling. *)
           let en = !e in
           en.meta <- en.meta + 1;
           if en.history_on || en.stack <> [] then begin
             let edge = new_edge s (if en.history_on then version id else 0) witness in
             if en.history_on then ev (History.Add_edge edge.id)
           end
       | _ -> put_node_at s id (fresh ()));
      if !counting then st.puts <- st.puts + 1;
      let v = force_slot s (thunk_of s) in
      if !counting then st.forces <- st.forces + 1;
      Obj.obj v
    end
