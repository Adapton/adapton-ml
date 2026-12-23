(* Fixed chunk order. One thunk visits its left subtree, checks its
   own chunk, publishes the next environment and visits the right. *)
let fixed init step =
  let id j field = Symbol.nat (1 + 4*j + field) in
  let src = Array.mapi (fun j (a,b) -> cell (id j 0) (a,b,-1)) chunks in
  let dst = Array.init m (fun j -> cell_at (id j 1)) in
  let env = Array.init (m+1) (fun j -> cell_at (id j 2)) in
  put env.(0) init;
  let visit (left,j,right) =
    Option.iter force left;
    let value = step env.(j) j (src.(j),dst.(j)) in
    put env.(j+1) value;
    Option.iter force right in
  let rec build lo hi =
    if lo=hi then None else
    let j = (lo+hi)/2 in
    let l = build lo j in
    let r = build (j+1) hi in
    Some (thunk (id j 3) visit (l,j,r)) in
  let root = Option.get (build 0 m) in
  let edit j x = let a,b = chunks.(j) in poke src.(j) (a,b,x) in
  let ask () = force root in
  let inspect () = Array.map (fun c -> Option.get (peek c)) dst in
  edit,ask,inspect
