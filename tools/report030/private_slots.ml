  (* Private leaves never participate in lookup or replacement. Slot
     identity, not the diagnostic name, distinguishes them. Allocate the
     whole array inside the construction timer, without forcing a leaf. *)
  if !e.history_on then fail "private slots cannot record history";
  let registered = if testing then ST.length !g.slots else 0 in
  let leaves = Array.mapi (fun _i src ->
    let body = { f = Obj.repr leaf; arg = Obj.repr src } in
    let node = N_thunk { body; space = !e.space; result = None;
                         result_meta = 0; trace = [||] } in
    let s = { name = nowhere.name; node; readers = [||]; nreaders = 0;
              active = false; dead = 0 } in
    (!g, !e.space, s)) sources in
  !g.nodes <- !g.nodes + n;
  if testing then (
    assert (ST.length !g.slots = registered);
    Array.iter (fun h ->
      let s = target h in
      assert (s != nowhere && s.nreaders = 0 && (thunk_of s).result = None)) leaves);
