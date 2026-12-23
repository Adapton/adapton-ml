(* Each row has a wide fixed trace over independent quantized inputs.
   One editor batch changes k distinct positions per row. *)
let width = int_of_string args.(2)
let k = int_of_string args.(3)
let seed = int_of_string args.(4)
let rows = 16
let n = rows*width
let rng = Stdlib.Random.State.make [|seed|]
let rand m = Stdlib.Random.State.int rng m
let initial = Array.init n (fun _ -> rand 1000)
let edits =
  let scratch = Array.copy initial in
  Array.init 128 (fun step ->
    Array.init (rows*k) (fun t ->
      let r = t/k and c = t mod k in
      (* One random position per equal-sized stratum. *)
      let i = r*width + c*(width/k) + rand (width/k) in
      let v = scratch.(i) lxor (if step mod 8=7 then 2 else 1) in
      scratch.(i)<-v; i,v))
let quantize v = v lsr 1
let weight i = 1 + i mod 17

let adapton () =
  let sources = Array.mapi (fun i v ->
    bind (cell_name (cell (Symbol.nat (i+1)) v))) initial in
  let make id f x = bind (thunk_name (thunk (Symbol.nat id) f x)) in
  let leaf s = quantize (read s) in
  let leaves = Array.mapi (fun i s -> make (n+1+i) leaf s) sources in
  let demand h : int =
    let s = target h in
    let v = force_inner detached [] s (thunk_of s) in
    if !counting then st.forces <- st.forces+1;
    Obj.obj v in
  let sum r =
    let acc = ref 0 in
    for i=0 to width-1 do
      acc:= !acc + weight i * demand leaves.(r*width+i)
    done;
    !acc in
  let roots = Array.init rows (fun r -> make (2*n+1+r) sum r) in
  let edit (i,v) = write true sources.(i) v in
  let ask out = Array.iteri (fun r h -> out.(r)<-demand h) roots in
  edit,ask

module I = Incremental.Make ()
let incremental () =
  I.State.set_max_height_allowed I.State.t 8192;
  let sources = Array.map (fun x -> I.Var.create x) initial in
  let leaves = Array.map (fun x -> I.map (I.Var.watch x) ~f:quantize) sources in
  let sum values =
    let rec loop i acc = function
      | [] -> acc
      | v::vs -> loop (i+1) (acc + weight i*v) vs in
    loop 0 0 values in
  let roots = Array.init rows (fun r ->
    let deps = Stdlib.List.init width (fun i -> leaves.(r*width+i)) in
    I.observe (I.map (I.all deps) ~f:sum)) in
  let edit (i,v) = I.Var.set sources.(i) v in
  let ask out =
    I.stabilize ();
    Array.iteri (fun r h -> out.(r)<-I.Observer.value_exn h) roots in
  edit,ask

let () =
  let enabled = ref false in assert (enabled:=true;true);
  if not !enabled then failwith "checks disabled";
  set_mode (if testing then Performance else Timing);
  reset_stats ();
  let gold = Array.copy initial and answers = Array.make rows 0 in
  let times = Array.make 129 0. and counts = Buffer.create 128 in
  let trace = Buffer.create 128 in
  let record v = Printf.bprintf trace "%d," v in
  if testing then Array.iter record initial;
  Gc.full_major ();
  let start = now () in
  let edit,ask = if args.(5)="peer" then incremental () else adapton () in
  for i=0 to 128 do
    if i>0 then Array.iter edit edits.(i-1);
    ask answers;
    times.(i)<-1e6 *. (now () -. start);
    if testing then (
      if i>0 then Array.iter (fun (j,v) -> gold.(j)<-v; record j; record v) edits.(i-1);
      Array.iteri (fun r answer ->
        let expected = ref 0 in
        for j=0 to width-1 do
          expected:= !expected + (1+j mod 17)*(gold.(r*width+j)/2)
        done;
        assert (answer= !expected); record answer) answers;
      if args.(5)<>"peer" then (
        let c = stats () in
        if i>0 then (
          assert (c.edge_signals=2*rows*k);
          assert (c.reevaluations=rows*(k+(if i mod 8=0 then 1 else 0))));
        Printf.bprintf counts "%d,%d,%d,%d,%d,%d,%d,%d,%d,%d,%d;"
          c.puts c.gets c.forces c.misses c.reevaluations c.edge_signals
          c.edge_alignments c.aligned_repairs c.repair_checks c.readers_scanned c.reuses;
        reset_stats ()))
  done;
  if testing then publish (Buffer.contents trace ^ "#" ^ Buffer.contents counts)
  else publish (String.concat " " (Array.to_list (Array.map (Printf.sprintf "%.0f") times)))
