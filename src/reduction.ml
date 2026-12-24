type 'a t = Empty of 'a | Root of 'a Engine.thunk

module Names = Hashtbl.Make (Symbol)

let make ~name ~empty ~leaf ~combine items =
  let n = Array.length items in
  if n = 0 then Empty empty
  else (
    let seen = Names.create n in
    Array.iter (fun (s, _) ->
        if Names.mem seen s then invalid_arg "Reduction.make: duplicate input name";
        Names.add seen s ()) items;
    let leaves = Symbol.tag name "leaf" and joins = Symbol.tag name "join" in
    let join (left, right) =
      let l = Engine.force left in
      let r = Engine.force right in
      combine l r
    in
    let rec build lo hi =
      if hi - lo = 1 then
        let s, x = items.(lo) in
        Engine.thunk (Symbol.call leaves s) leaf x
      else
        let mid = lo + (hi - lo) / 2 in
        let left = build lo mid in
        let right = build mid hi in
        (* Each boundary appears exactly once, before its right subtree. *)
        Engine.thunk (Symbol.call joins (fst items.(mid))) join (left, right)
    in
    Root (build 0 n))

let run = function Empty x -> x | Root t -> Engine.force t
