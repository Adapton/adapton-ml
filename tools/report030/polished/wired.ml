(* Fixed topology, full demand. A leaf reads its editable cell directly.
   The leaves-only control retains reduce_up and stores a handle in each
   static input leaf. The second variant prebuilds the gap thunks too. *)
open Adapton
module T = Level_tree

let build ~all reverse chunks =
  let inputs = Array.map (fun (s,b) -> cell (Symbol.tag s "input-leaf") b) chunks in
  let run (s,src) =
    let a = reverse (get src) in
    if Array.length a=0 then None
    else Some (cell (Symbol.tag s "output-leaf") (T.Element (s,a))) in
  let leaf i =
    let s = fst chunks.(i) in
    thunk (Symbol.tag s "reverse-leaf") run (s,inputs.(i)) in
  let join symbol l r = match l,r with
    | None,t | t,None -> t
    | Some left,Some right ->
        Some (cell (Symbol.tag symbol "output-gap")
                (T.Binary {symbol; level=Symbol.level symbol; left=right; right=left})) in
  let demand =
    if all then (
      let combine (symbol,l,r) =
        let left = force l in
        let right = force r in
        join symbol left right in
      let branch gap l r =
        let s = fst chunks.(gap) in thunk s combine (s,l,r) in
      let root = Eager.fold_shape chunks leaf branch in
      fun () -> force root)
    else (
      let input i =
        let s = fst chunks.(i) in
        cell (Symbol.tag s "leaf-handle") (T.Element (s,leaf i)) in
      let branch gap left right =
        let symbol = fst chunks.(gap) in
        cell (Symbol.tag symbol "input-gap")
          (T.Binary {symbol; level=Symbol.level symbol; left; right}) in
      let root = Eager.fold_shape chunks input branch in
      let element _ h = force h in
      fun () -> T.reduce_up (get root) None element join) in
  let edit j offset = put inputs.(j) (offset,snd (snd chunks.(j))) in
  let output = ref None in
  let ask () = output := demand () in
  let rec walk t acc = match Option.get (peek t) with
    | T.Empty -> assert false
    | T.Element (s,a) -> (s,a)::acc
    | T.Binary {left;right;_} -> walk left (walk right acc) in
  let inspect () = match !output with None -> [] | Some t -> walk t [] in
  edit,ask,inspect
