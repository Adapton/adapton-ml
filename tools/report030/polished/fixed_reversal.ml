(* Inserted inside the disposable Bound and Fixed engines. Handles are
   private to this session. Every leaf traces Get, Put. Every branch
   traces Force, Force, Put. This requires nonempty chunks throughout. *)
let demand h =
  let s = target h in
  let v = force_inner detached [] s (thunk_of s) in
  if !counting then st.forces <- st.forces+1;
  Obj.obj v

let build reverse chunks =
  let inputs = Array.map (fun (s,b) ->
    let c = cell (Symbol.tag s "input-leaf") b in bind (cell_name c)) chunks in
  let destination name = bind name, Adapton.cell_at name in
  let publish (h,c) v = write false h v; Some c in
  let run (s,src,dst) =
    let a = reverse (read src) in
    if Array.length a=0 then fail "empty chunk outside fixed trace";
    publish dst (T.Element (s,a)) in
  let leaf i =
    let s = fst chunks.(i) in
    let dst = destination (Symbol.tag s "output-leaf") in
    bind (thunk_name (thunk (Symbol.tag s "reverse-leaf") run (s,inputs.(i),dst))) in
  let combine (symbol,l,r,dst) =
    let left = demand l in
    let right = demand r in
    match left,right with
    | Some left,Some right ->
        publish dst (T.Binary {symbol; level=Symbol.level symbol; left=right; right=left})
    | _ -> fail "missing fixed child" in
  let branch gap l r =
    let s = fst chunks.(gap) in
    let dst = destination (Symbol.tag s "output-gap") in
    bind (thunk_name (thunk s combine (s,l,r,dst))) in
  let root = Eager.fold_shape chunks leaf branch in
  let edit j offset = write false inputs.(j) (offset,snd (snd chunks.(j))) in
  let output = ref None in
  let ask () = output := demand root in
  let rec walk t acc =
    match Option.get (peek (cell_at (Adapton.cell_name t))) with
    | T.Empty -> assert false
    | T.Element (s,a) -> (s,a)::acc
    | T.Binary {left;right;_} -> walk left (walk right acc) in
  let inspect () = match !output with None -> [] | Some t -> walk t [] in
  edit,ask,inspect

let validate n =
  let nodes,edges = graph_size () in
  assert(nodes=5*n-2 && edges=2*n+3*(n-1));
  assert((stats ()).misses=2*n-1)

(* In the Fixed correctness process, hold on to the opening arrays and
   the identities of their entries. No snapshots in time or space runs. *)
let opening = ref []
let check_reuse first =
  if first then (
    ST.iter (fun (s:slot) -> match s.node with
      | N_thunk t -> opening := (s,t.trace,Array.copy t.trace) :: !opening
      | _ -> ()) !g.slots);
  Stdlib.List.iter (fun (s,trace,entries) ->
    assert ((thunk_of s).trace == trace);
    Array.iteri (fun i (x:edge) ->
      assert(x == entries.(i) && x.live && not x.signaled)) trace) !opening
