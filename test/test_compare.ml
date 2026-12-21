open Adapton

let check mode observe pred label =
  set_mode mode;
  let c = cell (Symbol.text "weight") 4 in
  let t = thunk (Symbol.text "observe") (fun c -> observe c 5) c in
  let before = ref 4 in
  assert (force t = pred 4 5);
  Stdlib.List.iter (fun v ->
    reset_stats ();
    put c v;
    let changed = pred !before 5 <> pred v 5 in
    let answer = force t in
    assert (answer = pred v 5);
    let n = if mode <> Timing && changed then 1 else 0 in
    assert ((stats ()).edge_signals = n && (stats ()).reevaluations = n);
    before := v) [3; 5; 6; 9; 5; 4];
  reset_stats ();
  put c 5;
  put c 7;
  put c 4;
  assert (force t = pred 4 5);
  assert ((stats ()).reevaluations = 0);
  if mode = History then
    assert (Stdlib.List.exists (fun (_,_,(e:History.edge)) ->
      match e.action with History.A_get (_,Some s) -> s = label | _ -> false)
      (history ()).edges)
  else assert ((history ()).edges = [])

let () =
  Stdlib.List.iter (fun mode ->
    check mode get_lt ( < ) "<5";
    check mode get_gt ( > ) ">5";
    check mode get_eq ( = ) "=5") [Timing; Performance; History];
  set_mode Performance;
  let w = cell (Symbol.text "w") 6 and bound = cell (Symbol.text "bound") 4 in
  let t = thunk (Symbol.text "changing") (fun (c,b) -> get_lt c (get b)) (w,bound) in
  assert (not (force t));
  put bound 8;
  assert (force t);
  put w 8;
  assert (not (force t))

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

(* A changed integer can leave the observed Boolean unchanged. Check both
   stored values and the propagation decisions, including a net-zero edit. *)
let () =
  set_mode History;
  let x = cell (Symbol.text "x") 2 in
  let t = thunk (Symbol.text "small") (fun c -> get_lt c 5) x in
  let demand expected =
    assert (force t = expected);
    checkpoint t
  in
  let relation name =
    let cp = Stdlib.List.hd (Stdlib.List.rev (history ()).checkpoints) in
    let row = Stdlib.List.find (fun (r : History.comparison) ->
        match r.after with
        | Some id -> id.space = Some name
        | None -> false) cp.comparisons in
    row.relation
  in
  demand true;
  reset_stats ();
  put x 4;
  demand true;
  assert ((stats ()).edge_signals = 0 && (stats ()).reevaluations = 0);
  assert (relation (cell_name x) = "changed" && relation (thunk_name t) = "same");
  reset_stats ();
  put x 5;
  put x 4;
  demand true;
  assert (count_vector_v8 () = [|2;0;1;0;0;1;1;1;1;1|]);
  assert (relation (cell_name x) = "same" && relation (thunk_name t) = "same");
  reset_stats ();
  put x 5;
  demand false;
  assert (relation (cell_name x) = "changed" && relation (thunk_name t) = "changed")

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
