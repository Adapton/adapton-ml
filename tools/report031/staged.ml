(* In the matrix executable, after the original definitions. Link a
   compiler-emitted plan to this graph before the opening demand. *)
let staged_product direct =
  let inputs,tree = Plan.select n in
  let make which=Array.of_list (List.map (fun row -> cell (which row) (-1,-1)) inputs) in
  let a=make (fun (_,x,_)->x) in
  let b=make (fun (_,_,y)->y) in
  let reader c=if direct then bind_input c else fun () -> get c in
  let x=Array.map reader a and y=Array.map reader b in
  let rec body (shape:Plan.branch) = match shape with
    | Plan.Tile -> (fun (i,_p,j,_q) ->
        multiply i j starts.(i) (stop i) [||] starts.(j) (size j) (x.(i)()) (y.(j)()))
    | Plan.Pair(l,r) ->
        let left_child=link l and right_child=link r in
        (fun _ -> Branch(left_child(),right_child()))
  and link (name,arg,shape) =
    let f=body shape in
    if client="fixed" then bind_fixed name f arg else if direct then bind_memo name f arg else fun () -> memo name f arg in
  let name,arg,shape=tree in
  let root=thunk name (body shape) arg in
  (fun h v -> put (if side="A" then a.(h) else b.(h)) v),
  (fun () -> force root)
