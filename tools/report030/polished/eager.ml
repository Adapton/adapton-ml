(* Whole reversal only. The input and mirrored output use disjoint cell
   names. Each gap keeps its identity and priority when its children swap. *)
open Adapton
module T = Level_tree

let fold_shape chunks leaf_at branch =
  (* Cartesian tree of gaps. Pop equal levels to match the rightmost
     maximum chosen by from_list. Construction costs linear time. *)
  let n = Array.length chunks in
  let left = Array.make n 0 and right = Array.make n 0 in
  let stack = Array.make n 0 and top = ref 0 in
  let level i = Symbol.level (fst chunks.(i)) in
  for i=1 to n-1 do
    while !top>0 && level stack.(!top-1) <= level i do
      decr top;
      left.(i) <- stack.(!top)
    done;
    if !top>0 then right.(stack.(!top-1)) <- i;
    stack.(!top) <- i;
    incr top
  done;
  let rec tree gap leaf =
    if gap=0 then leaf_at leaf else
    let l = tree left.(gap) (gap-1) in
    let r = tree right.(gap) gap in
    branch gap l r in
  tree stack.(0) 0

let build ?(memo_leaf=false) reverse chunks =
  let inputs = Array.map (fun (s,b) ->
    cell (Symbol.tag s "input-leaf") (T.Element (s,b))) chunks in
  let input = fold_shape chunks (Array.get inputs) (fun gap left right ->
    let symbol = fst chunks.(gap) in
    cell (Symbol.tag symbol "input-gap")
      (T.Binary {symbol; level=Symbol.level symbol; left; right})) in
  let element s block =
    let a = reverse block in
    if Array.length a=0 then None
    else Some (cell (Symbol.tag s "output-leaf") (T.Element (s,a))) in
  (* Keep a stable function across demands. Only a changed block should
     re-run its leaf body, even when the parent reads both children. *)
  let element =
    if not memo_leaf then element else
    let run (s,b) = element s b in
    fun s b -> memo (Symbol.tag s "reverse-leaf") run (s,b) in
  let join symbol l r = match l,r with
    | None,t | t,None -> t
    | Some left,Some right ->
        Some (cell (Symbol.tag symbol "output-gap")
                (T.Binary {symbol; level=Symbol.level symbol; left=right; right=left})) in
  let edit j offset =
    let s,(_,items) = chunks.(j) in
    put inputs.(j) (T.Element (s,(offset,items))) in
  let output = ref None in
  let ask () = output := T.reduce_up (get input) None element join in
  let rec walk t acc = match Option.get (peek t) with
    | T.Empty -> assert false
    | T.Element (s,a) -> (s,a)::acc
    | T.Binary {left;right;_} -> walk left (walk right acc) in
  let inspect () = match !output with None -> [] | Some t -> walk t [] in
  edit,ask,inspect
