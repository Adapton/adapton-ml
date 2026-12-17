open Adapton

let sort a = Array.sort Int.compare a; a
let leaf c = sort (Array.copy (get c))

let join (left, right, cap) =
  let a = force left in
  let b = force right in
  let na = Array.length a and nb = Array.length b in
  let i = ref 0 and j = ref 0 in
  let n = min cap (na + nb) in
  let out = Array.make n 0 in
  while !i + !j < n && !i < na && !j < nb do
    let k = !i + !j in
    if a.(!i) <= b.(!j) then (out.(k) <- a.(!i); incr i)
    else (out.(k) <- b.(!j); incr j)
  done;
  let k = !i + !j in
  if k < n then
    (if !i = na then Array.blit b !j out k (n-k)
     else Array.blit a !i out k (n-k));
  out

let observe edits update demand =
  Array.init (1 + Array.length edits) (fun i ->
    if i > 0 then update edits.(i - 1);
    demand ())

let incremental xs edits cap =
  set_mode Timing;
  let cells = Array.mapi (fun i x -> cell (Symbol.text ("x" ^ string_of_int i)) x) xs in
  let rec build i lo hi =
    let name = Symbol.text ("t" ^ string_of_int i) in
    if hi - lo = 1 then thunk name leaf cells.(lo)
    else
      let mid = (lo + hi) / 2 in
      let left = build (2*i) lo mid in
      let right = build (2*i+1) mid hi in
      thunk name join (left, right, cap)
  in
  let root = build 1 0 (Array.length cells) in
  observe edits (fun (i,x) -> put cells.(i) x) (fun () -> force root)

let plain xs edits =
  let blocks = Array.copy xs in
  observe edits (fun (i,x) -> blocks.(i) <- x)
    (fun () -> sort (Array.concat (Array.to_list blocks)))

let trial n seed m rotation =
  let state = ref seed in
  let xs = Array.init (n / 256) (fun _ -> Array.init 256 (fun _ ->
    state := (!state * 48271) mod 2147483647; !state)) in
  let edits = Array.init m (fun i ->
    let p = (11 + 37*i) mod Array.length xs in
    let block = Array.copy xs.(p) in
    block.(0) <- -i-1;
    p, block) in
  let caps = [|0; 256; n/10; n|] in
  let times = Array.make 4 0. in
  let rows = Array.make 4 [||] in
  for k = 0 to 3 do
    let j = (k + rotation) mod 4 in
    reset ();
    Gc.full_major ();
    let start = Unix.gettimeofday () in
    rows.(j) <- (if j = 0 then plain xs edits else incremental xs edits caps.(j));
    times.(j) <- (Unix.gettimeofday () -. start) *. 1e9
  done;
  for j = 1 to 3 do
    Array.iteri (fun i row ->
      if row <> Array.sub rows.(0).(i) 0 caps.(j) then failwith "wrong prefix") rows.(j)
  done;
  Printf.printf "%.0f %.0f %.0f %.0f\n%!" times.(0) times.(1) times.(2) times.(3)

let () =
  try while true do Scanf.sscanf (read_line ()) "%d %d %d %d" trial done
  with End_of_file -> ()
