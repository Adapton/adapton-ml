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

let rec fixed_tree leaf first count =
  let open Standing in
  let result =
    if count = 1 then leaf first
    else (
      let half = count/2 in
      let a = fixed_tree leaf first half in
      let b = fixed_tree leaf (first+half) (count-half) in
      map2 a b ~f:(fun (x,p) (y,q) -> (x*q+y) land mask, (p*q) land mask)) in
  set_equal result (=);
  result

let fixed cells k =
  fixed_tree (fun i -> Standing.map (Standing.watch cells.(i))
    ~f:(fun b -> reduce b k (fun () -> assert false)))

let adapter data k w size edits trace =
  let module B = Standing.Byte_blocks in
  let batches = Array.init (Array.length edits/size) (fun i ->
    Array.init size (fun j ->
      let pos,v = edits.(i*size+j) in pos,Char.chr v)) in
  set_mode (if trace then History else Timing);
  let samples = Array.make (1+Array.length batches) (0,0) in
  let start = now () in
  let r = Standing.create ~clock:(Symbol.nat 0) in
  let writer = Result.get_ok (B.create r ~data ~width:w) in
  let leaves = B.leaves writer in
  let g = Standing.group () in
  (* The reduction only reads this view. No mutable alias escapes. *)
  let leaf i = Standing.map leaves.(i) ~f:(fun s ->
    reduce (Bytes.unsafe_of_string s) k (fun () -> assert false)) in
  let obs = Standing.observe_local g (fixed_tree leaf 0 (Array.length leaves)) in
  let first = Standing.value obs in
  samples.(0) <- now () - start, fst first;
  Array.iteri (fun i batch ->
    let t = now () in
    Result.get_ok (B.publish writer batch);
    Standing.stabilize g;
    let answer = Standing.value obs in
    samples.(i+1) <- now () - t, fst answer) batches;
  if trace then print_endline (History.to_json (history ()))
  else Array.iter (fun (ns,a) -> Printf.printf "%d,%d\n" ns a) samples

let batches () =
  let mode = Sys.argv.(2) in
  let arg i = int_of_string Sys.argv.(i) in
  let k = arg 3 and w = arg 4 and size = arg 5 in
  let raw = In_channel.input_all stdin in
  (* Avoid argv limits. Each little-endian word packs a 24-bit position
     above the replacement byte. Decode and validate outside timing. *)
  let mode,edits,data =
    if String.starts_with ~prefix:"session-" mode then (
      let n = arg 6 in
      let bytes = String.length raw - n in
      if k<>0 || n<=0 || n>1 lsl 24 || w<=0 || n mod w<>0 || size<=0 ||
         bytes<0 || bytes mod 4<>0 || bytes/4 mod size<>0 then invalid_arg "layout";
      let edits = Array.init (bytes/4) (fun i ->
        let x = Int32.to_int (String.get_int32_le raw (n+4*i)) in
        let pos = (x lsr 8) land 0xffffff in
        if pos >= n then invalid_arg "position";
        pos,x land 255) in
      String.sub mode 8 (String.length mode-8), edits, Bytes.of_string (String.sub raw 0 n))
    else
      mode, Array.init ((Array.length Sys.argv - 6)/2) (fun i -> arg (6+2*i), arg (7+2*i)),
      Bytes.of_string raw in
  let n = Bytes.length data in
  if String.starts_with ~prefix:"select-" mode then
    Demand.selective reduce (String.sub mode 7 (String.length mode - 7)) k w size edits data
  else if String.starts_with ~prefix:"demand-" mode then
    Demand.run reduce (String.sub mode 7 (String.length mode - 7)) k w size edits data
  else (
  if mode = "adapter" || mode = "trace" then
    adapter (Bytes.to_string data) k w size edits (mode = "trace")
  else (
  set_mode Timing;
  let start = now () in
  let mode,data = if mode="copy-buffered" then "buffered",Bytes.copy data else mode,data in
  let block j = Bytes.sub data (j*w) w in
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
  Array.iter (fun (ns,a) -> Printf.printf "%d,%d\n" ns a) samples))

let () = if Sys.argv.(1) = "--batch" then batches () else single ()
