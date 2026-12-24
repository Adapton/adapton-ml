  (* Only for top-level roots without readers. Every edge observes one
     independent, pure integer leaf. Settling one cannot signal another. *)
  let saved (x:edge) =
    match x.action with Forced (v,[]) -> v | _ -> fail "expected integer force" in
  let step = ref 0 in
  let reduce r h =
    let t = thunk_of (target h) in
    match t.result with
    | None -> demand h
    | Some cached ->
        let changed = ref false in
        let settle (x:edge) =
          let before = saved x in
          let after = force_inner x [] x.target (thunk_of x.target) in
          (* Reevaluation updates this same edge, including its observation. *)
          if x.signaled then set_signaled x false;
          if before != after then changed := true in
        for i=0 to width-1 do
          let x = t.trace.(i) in
          if x.signaled then settle x
        done;
        if testing then (
          assert (!changed = (!step mod 8=0));
          assert (Array.length t.trace=width);
          Array.iteri (fun i (x:edge) ->
            assert (x.live && not x.signaled && x.target == target leaves.(r*width+i));
            assert ((thunk_of x.target).result = Some (saved x))) t.trace);
        if not !changed then (Obj.obj cached : int)
        else (
          let acc = ref 0 in
          for i=0 to width-1 do
            acc := !acc + weight i * (Obj.obj (saved t.trace.(i)) : int)
          done;
          t.result <- Some (Obj.repr !acc);
          t.result_meta <- !e.meta;
          !acc) in
  let ask out =
    Array.iteri (fun r h -> out.(r)<-reduce r h) roots;
    if testing then incr step in
