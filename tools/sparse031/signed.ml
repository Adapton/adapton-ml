(* Counts only. A single row-major product demand after each scalar edit. *)
open Adapton
type strategy = Plain | Branch | Projected
let classify = function 0 -> 0 | 1 -> 1 | -1 -> -1 | _ -> 2
let entry x = classify x, x
let tag = [Proj.field 0] and payload = [Proj.field 1]
let multiplies = ref 0
let mul x y = incr multiplies; x*y
let term strategy a b =
  match strategy with
  | Plain -> mul (snd (get a)) (snd (get b))
  | Branch | Projected ->
    let kind c : int = if strategy=Projected then get_at c tag else fst (get c) in
    let value c : int = if strategy=Projected then get_at c payload else snd (get c) in
    let x = kind a in
    if x=0 then 0 else
    let y = kind b in
    let decode k c = if k=2 then value c else k in
    match x,y with
    | _,0 -> 0
    | 1,_ -> decode y b
    | -1,_ -> -(decode y b)
    | _,1 -> value a
    | _,-1 -> -(value a)
    | _ -> mul (value a) (value b)

let n = 24
let size = n*n
let run seed strategy =
  reset (); set_mode Performance;
  let state = ref seed in
  let draw bound = state := !state * 48271 mod 2147483647; !state mod bound in
  let input = Array.init (2*size) (fun _ ->
    match draw 32 with 0|1|2 -> 1 | 3|4|5 -> -1 | 6 -> 3 | 7 -> -4 | _ -> 0) in
  (* The first row of B masks every edit of A[0,0]. *)
  Array.fill input size n 0; input.(0) <- 3;
  let cells = Array.mapi (fun i x -> cell (Symbol.nat i) (entry x)) input in
  let dot i =
    let sum = ref 0 in
    for k=0 to n-1 do
      sum := !sum + term strategy cells.(i/n*n+k) cells.(size+k*n+i mod n)
    done; !sum in
  let dots = Array.init size (fun i -> thunk (Symbol.nat (2*size+i)) dot i) in
  let root = thunk (Symbol.nat (3*size)) (fun () -> Array.map force dots) () in
  let check () =
    let out = force root in
    Array.iteri (fun i v ->
      let sum = ref 0 in
      for k=0 to n-1 do
        sum := !sum + input.(i/n*n+k)*input.(size+k*n+i mod n)
      done;
      assert (v= !sum)) out in
  let edit i x =
    input.(i) <- x; put cells.(i) (entry x); check () in
  check ();
  reset_stats (); edit 0 5;
  assert (if strategy=Projected then (stats()).edge_signals=0
          else (stats()).aligned_repairs=1);
  reset_stats (); edit 0 1;
  assert ((stats()).aligned_repairs=1);
  edit 0 3;
  (* Reveal the previously masked payload, then change it without changing its tag. *)
  edit size (-1); edit 0 5; edit size 0; edit 0 3;
  reset_stats (); multiplies := 0;
  for j=0 to 63 do
    let i = (j mod 2)*size + draw size in
    let old = input.(i) in
    let x = [|0;1;-1;3;5|].(j/2 mod 5) in
    edit i (if old=x then (if x=0 then 1 else 0) else x); edit i old
  done;
  let s=stats () in
  Printf.printf "SIGNED %d %s %d %d %d %d %d %d\n" seed
    (match strategy with Plain->"plain"|Branch->"branch"|Projected->"projected")
    !multiplies s.edge_signals s.repair_checks s.edge_alignments s.aligned_repairs s.reevaluations

let () = Stdlib.List.iter (fun seed ->
  Stdlib.List.iter (run seed) [Plain;Branch;Projected]) [17;42;73]
