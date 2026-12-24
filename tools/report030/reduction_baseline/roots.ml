  (* Like #73, private handles belong to this one fast-mode session.
     The shared marker is used by identity only, never as a registry key. *)
  if not (observing ()) then failwith "expected a top-level fast-mode plan";
  let make (type a) (f : a -> int) (x : a) =
    let body = { f = Obj.repr f; arg = Obj.repr x } in
    let node = N_thunk { body; space = !e.space; result = None;
                         result_meta = 0; trace = [||] } in
    !e.meta <- !e.meta + 1;
    !g.nodes <- !g.nodes + 1;
    { name = private_label; node; readers = [||]; nreaders = 0;
      active = false; dead = 0 }
  in
  let demand s : int =
    let v = force_slot s (thunk_of s) in
    if !counting then st.forces <- st.forces + 1;
    Obj.obj v
  in
  let join (l,r) = let x = demand l in let y = demand r in x+y in
  let rec build lo hi =
    if hi-lo = 1 then make leaf (lo,sources.(lo))
    else make join (children lo hi)
  and children lo hi =
    let mid = lo + (hi-lo)/2 in
    let l = build lo mid in
    let r = build mid hi in
    l,r
  in
  (* ROOTS *)
  if testing then begin
    assert (fst (graph_size ()) = 3*n-rows);
    Array.iter (fun root -> assert ((thunk_of (slot root)).result = None)) roots
  end;
  (* Test only. Check every edge identity after every batch, including
     the reverse connection from each private child to its parent. *)
  let snapshots = ref [] in
  let rec capture s =
    let trace = (thunk_of s).trace in
    snapshots := (s,trace,Array.copy trace) :: !snapshots;
    Array.iter (fun (x:edge) ->
      if x.target.name == private_label then capture x.target) trace
  in
  let ask out =
    Array.iteri (fun r root -> out.(r) <- read_root root) roots;
    if testing then begin
      if !snapshots = [] then (
        Array.iter (fun root -> capture (slot root)) roots;
        assert (Stdlib.List.length !snapshots = 2*n-rows));
      Stdlib.List.iter (fun (s,trace,edges) ->
        assert ((thunk_of s).trace == trace);
        Array.iteri (fun i (x:edge) ->
          assert (x == trace.(i) && x.live && not x.signaled && x.source == s);
          if x.target.name == private_label then
            assert (x.target.nreaders = 1 && x.target.readers.(0) == x)) edges)
        !snapshots
    end
  in
  edit,ask
