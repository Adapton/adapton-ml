open Adapton

let () =
  set_mode Performance;
  let open Level_tree in
  let input = Array.init 16 (fun i -> Symbol.nat i, i) in
  let tree = Option.get (from_list (List.of_array (chunk_input input 2))) in
  let kernel (n,xs) =
    let pick f = Array.of_list (Stdlib.List.filter f (Array.to_list xs)) in
    pick (fun (_,x) -> x < n), pick (fun (_,x) -> x > n)
  in
  let rec values t = match get t with
    | Empty -> []
    | Element (_,xs) -> Stdlib.List.map snd (Array.to_list xs)
    | Binary {left;right;_} -> values left @ values right in
  let collect = function None -> [] | Some t -> values t in
  let split n =
    let l,r = split_filter ~space:(Symbol.text "split") kernel n tree in
    collect l, collect r in
  Stdlib.List.iter (fun n ->
    let all = Stdlib.List.init 16 Fun.id in
    assert (split n = (Stdlib.List.filter (fun x -> x < n) all,
                       Stdlib.List.filter (fun x -> x > n) all))) [5;0;15;8;5]

(* Reuse the other leaf when an edit moves an occurrence across the bound.
   Dropping the empty side contracts the gap. Undo must rebuild it in order. *)
let () =
  let open Level_tree in
  Stdlib.List.iter (fun mode ->
    set_mode mode;
    let a = Symbol.text "a" and b = Symbol.text "b" in
    let left = leaf_of a [|a, 1|] and right = leaf_of b [|b, 2|] in
    let tree = cell (Symbol.text "input") (Binary {symbol=b; level=Symbol.level b; left; right}) in
    let calls = ref 0 in
    let kernel (bound, chunk) =
      incr calls;
      Array.of_list (Stdlib.List.filter (fun (_,v) -> v < bound) (Array.to_list chunk)),
      Array.of_list (Stdlib.List.filter (fun (_,v) -> v > bound) (Array.to_list chunk))
    in
    let rec values t = match get t with
      | Empty -> []
      | Element (_,xs) -> Stdlib.List.map snd (Array.to_list xs)
      | Binary {left;right;_} -> values left @ values right in
    let collect = function None -> [] | Some t -> values t in
    let check expected n =
      calls := 0;
      let l,r = split_filter ~space:(Symbol.text "split") kernel 5 tree in
      assert ((collect l, collect r) = expected);
      assert (!calls = n)
    in
    check ([1;2],[]) 2;
    check ([1;2],[]) 0;
    put left (Element (a,[|a,7|]));
    check ([2],[7]) 1;
    put left (Element (a,[|a,5|]));
    check ([2],[]) 1;
    put left (Element (a,[|a,1|]));
    check ([1;2],[]) 1
  ) [Timing; Performance; History]
