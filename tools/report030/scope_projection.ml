(* A parent orders the visits, but never reads a child's answer array.
   The editor reads those arrays from the individual settled thunks.
   The view is current only after the outer force. *)
let projected init step =
  let id j field = Symbol.nat (1 + 4*j + field) in
  let src = Array.mapi (fun j (a,b) -> cell (id j 0) (a,b,-1)) chunks in
  let env = Array.init (m+1) (fun j -> cell_at (id j 2)) in
  let handles = Array.make m None in
  put env.(0) init;
  let done_field = [Proj.field 0] in
  let demand t : unit = force_at t done_field in
  let visit (left,j,right) =
    Option.iter demand left;
    let value,result = step env.(j) src.(j) in
    put env.(j+1) value;
    Option.iter demand right;
    (),result in
  let rec build lo hi =
    if lo=hi then None else
    let j = (lo+hi)/2 in
    let l = build lo j in
    let r = build (j+1) hi in
    let t = thunk (id j 3) visit (l,j,r) in
    handles.(j) <- Some t;
    Some t in
  let root = Option.get (build 0 m) in
  let edit j x = let a,b = chunks.(j) in poke src.(j) (a,b,x) in
  let ask () = demand root in
  let inspect () = Array.map (fun t -> snd (Option.get (peek_thunk (Option.get t)))) handles in
  edit,ask,inspect
