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

let single () =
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

let rec fixed cells k first count =
  let open Standing in
  let result =
    if count = 1 then map (watch cells.(first)) ~f:(fun b -> reduce b k (fun () -> assert false))
    else (
      let half = count/2 in
      let a = fixed cells k first half in
      let b = fixed cells k (first+half) (count-half) in
      map2 a b ~f:(fun (x,p) (y,q) -> (x*q+y) land mask, (p*q) land mask)) in
  set_equal result (=);
  result

let batches () =
  let mode = Sys.argv.(2) in
  let arg i = int_of_string Sys.argv.(i) in
  let k = arg 3 and w = arg 4 and size = arg 5 in
  let edits = Array.init ((Array.length Sys.argv - 6)/2) (fun i -> arg (6+2*i), arg (7+2*i)) in
  let data = Bytes.of_string (In_channel.input_all stdin) in
  let n = Bytes.length data in
  assert (k < 2 && n mod w = 0 && Array.length edits mod size = 0);
  set_mode Timing;
  let block j = Bytes.sub data (j*w) w in
  let start = now () in
  let write, demand =
    match mode with
    | "fresh" -> ignore, (fun _ -> reduce data k (fun () -> assert false))
    | "direct" | "group" ->
      let control = cell (Symbol.nat 0) 2 in
      let cs = Array.init (n/w) (fun i -> cell (Symbol.nat (n+1+i)) (block i)) in
      let root = build cs k control 1 0 (n/w) in
      let write j = put cs.(j) (block j) in
      if mode = "direct" then write, (fun _ -> force root)
      else (
        let g = Standing.group () in
        let obs = Standing.observe g root in
        write, (fun step ->
          if step > 0 then Standing.stabilize g;
          Standing.value obs))
    | "region" | "buffered" | "eager" ->
      let r = Standing.create ~clock:(Symbol.nat 0) in
      let inputs = Array.init (n/w) (fun i -> Standing.input r (block i)) in
      let g = Standing.group () in
      let obs = Standing.observe_local g (fixed inputs k 0 (n/w)) in
      let seen = if mode = "buffered" then Array.make (n/w) false else [||] in
      let touched = ref [] in
      let publish j = Standing.set inputs.(j) (block j) in
      let write j =
        if mode = "buffered" then (
          if not seen.(j) then (seen.(j) <- true; touched := j :: !touched))
        else (publish j; if mode = "eager" then Standing.stabilize g) in
      write, (fun step ->
        Stdlib.List.iter (fun j -> publish j; seen.(j) <- false) (Stdlib.List.rev !touched);
        touched := [];
        if step > 0 && mode <> "eager" then Standing.stabilize g;
        Standing.value obs)
    | _ -> invalid_arg "bad mode" in
  let samples = Array.init (1 + Array.length edits / size) (fun step ->
    let t = if step = 0 then start else now () in
    if step > 0 then (
      for at = (step-1)*size to step*size-1 do
        let i,v = edits.(at) in
        Bytes.set data i (Char.chr v);
        write (i/w)
      done);
    let answer = demand step in
    now () - t, fst answer) in
  Array.iter (fun (ns,a) -> Printf.printf "%d,%d\n" ns a) samples

let () = if Sys.argv.(1) = "--batch" then batches () else single ()
