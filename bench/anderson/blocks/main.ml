(* Chunked sequence and shading kernels. See docs/anderson/blocks. *)
open Adapton
external now : unit -> int = "anderson_ns"
let mask = (1 lsl 30) - 1

let reduce data kind control =
  let sum = ref 0 and power = ref 1 in
  if kind < 2 then (
    let limit = if kind = 0 then 255 else 125 in
    Bytes.iter (fun c ->
      let v = Char.code c in
      if v < limit then (
        sum := (!sum * 257 + v) land mask;
        power := (!power * 257) land mask)) data)
  else (
    let colors = [|17;61;111;0|] in
    let reads_blue c =
      let i = Char.code c - 1 in
      i >= 0 && (i / 4 = 2 || i mod 4 = 2) in
    let light = if kind = 3 then control () else (
      if Bytes.exists reads_blue data then colors.(2) <- control ();
      2) in
    Bytes.iter (fun c ->
      let i = Char.code c - 1 in
      if i >= 0 then
        sum := !sum + light * (3 * colors.(i/4) + colors.(i mod 4))) data);
  !sum, !power

let leaf (c,k,x) = reduce (get c) k (fun () -> get x)
let join (l,r,k) =
  let a,p = force l in
  let b,q = force r in
  if k < 2 then ((a*q+b) land mask, (p*q) land mask) else (a+b,1)

let rec build cells k x id first count =
  let name = Symbol.nat id in
  if count = 1 then thunk name leaf (cells.(first),k,x)
  else
    let half = count/2 in
    let l = build cells k x (2*id) first half in
    let r = build cells k x (2*id+1) (first+half) (count-half) in
    thunk name join (l,r,k)

let () =
  let arg i = int_of_string Sys.argv.(i) in
  let k = arg 1 and w = arg 2 in
  let x = ref (if k = 2 then 111 else 2) in
  let data = Bytes.of_string (In_channel.input_all stdin) in
  let n = Bytes.length data in
  set_mode Timing;
  let state = lazy (
    let control = cell (Symbol.nat 0) !x in
    let cs = Array.init (n/w) (fun i ->
      cell (Symbol.nat (n+1+i)) (Bytes.sub data (i*w) w)) in
    cs, control, build cs k control 1 0 (n/w)) in
  let samples = Array.init ((Array.length Sys.argv - 3)/2) (fun step ->
    let i = arg (3+2*step) and v = arg (4+2*step) in
    let t = now () in
    let answer =
      if w = 0 then (
        if step > 0 then (if k < 2 then Bytes.set data i (Char.chr v) else x := v);
        reduce data k (fun () -> !x))
      else (
        let cs, control, root = Lazy.force state in
        if step > 0 then (
          if k < 2 then (
            let c = cs.(i/w) in
            let b = Bytes.copy (get c) in
            Bytes.set b (i mod w) (Char.chr v);
            put c b)
          else put control v);
        force root) in
    now () - t, fst answer) in
  Array.iter (fun (ns,a) -> Printf.printf "%d,%d\n" ns a) samples
