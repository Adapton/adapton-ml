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
