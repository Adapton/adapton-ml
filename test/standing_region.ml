open Adapton
module S = Standing
let n = Symbol.text
let rejects f = match f () with exception Invalid_argument _ -> () | _ -> assert false

let () =
  let g = S.group () in
  let flag = cell (n "guard") true in
  let x = cell (n "x") 1 and y = cell (n "y") 9 in
  let pick = thunk (n "pick") (fun () -> get (if get flag then x else y)) () in
  let r = S.create ~clock:(n "clock") in
  let a = S.input r 2 in
  let b = S.import r (fun () -> force pick) in
  ignore (S.import r (fun () -> failwith "unused input"));
  let left = S.map (S.watch a) ~f:(fun i -> i mod 2) in
  let right = S.map2 (S.watch a) b ~f:( + ) in
  let result = S.map2 left right ~f:(fun i j -> i,j) in
  assert (S.height result=2);
  let out = S.thunk ~name:(n "out") result in
  let root = thunk (n "ordinary") (fun () -> snd (force out)) () in
  let first = S.observe g out and second = S.observe g out in
  assert (S.evaluations r=5 && force root=3);
  S.set a 4; S.set a 5; put x 7;
  S.stabilize g;
  assert (S.evaluations r=10 && S.value first=(1,12) && force root=12);
  S.release first; S.release first;
  put flag false;
  S.stabilize g;
  assert (S.value second=(1,14));
  let before = S.evaluations r in
  put x 8; S.stabilize g;
  assert (S.evaluations r=before);
  S.release second;
  S.set a 18; S.stabilize g;
  assert (S.evaluations r=before && force root=27);
  rejects (fun () -> S.value second);
  rejects (fun () -> S.input r 1);
  let r2 = S.create ~clock:(n "clock2") in
  let k = S.input r2 0 in
  rejects (fun () -> S.map2 (S.watch k) b ~f:( + ));
  let even = S.map (S.watch k) ~f:(fun i -> i mod 2) in
  let z = S.thunk ~name:(n "z") (S.map even ~f:succ) in
  let obs = S.observe g z in
  S.set k 2; S.stabilize g;
  assert (S.evaluations r2=5 && S.value obs=1);
  S.set k 3; S.set k 2; S.stabilize g;
  assert (S.evaluations r2=6);
  for i=0 to 200 do
    S.set a i; put flag (i mod 3=0); put y (i+1);
    assert (force root=i+(if i mod 3=0 then 8 else i+1))
  done;
  let r3 = S.create ~clock:(n "clock3") in
  let input = S.input r3 2 in
  let arr = S.map (S.watch input) ~f:(fun i -> [|i mod 2|]) in
  S.set_equal arr (fun a b -> a=b);
  let bundle = S.all [arr;arr] in
  let shared = S.thunk ~name:(n "bundle") bundle in
  let answer = force shared in
  S.set input 4;
  assert (force shared == answer && S.evaluations r3=5);
  S.set input 5;
  assert (force shared = [[|1|];[|1|]] && S.evaluations r3=8);
  rejects (fun () -> S.set_equal arr (=));
  reset ();
  rejects (fun () -> S.set k 4)

let () =
  (* A changed destination must wake later chunks in this same batch.
     Step 2 can stop reading step 1, and step 4 reads step 0 directly. *)
  let g = S.group () in
  let cells = Array.init 6 (fun i -> cell (Symbol.nat i) 1) in
  let items = Array.mapi (fun i c -> Symbol.nat (20+i),(i,c)) cells in
  let calls = ref [] and result = Array.make 6 0 in
  let step before _ (i,c) =
    calls := i :: !calls;
    let x = get c in
    let y = if i=4 then get cells.(0) else if x=0 then 0 else get before in
    result.(i) <- x+y;
    result.(i) in
  let o = S.loop g ~name:(n "sequence") items ~init:0 step in
  let expect order values =
    assert (Stdlib.List.rev !calls = order && result=values);
    calls := [] in
  expect [0;1;2;3;4;5] [|1;2;3;4;2;3|];
  poke cells.(2) 0; put cells.(0) 3; put cells.(0) 2;
  S.stabilize g;
  expect [0;1;2;3;4;5] [|2;3;0;1;3;4|];
  put cells.(1) 5;
  S.value o;
  expect [1] [|2;7;0;1;3;4|];
  scratch (fun () -> put cells.(0) 9);
  S.stabilize g;
  assert (!calls=[]);
  put cells.(2) 1;
  S.stabilize g;
  expect [2;3] [|2;7;8;9;3;4|];
  put cells.(0) 0; put cells.(0) 2; S.stabilize g;
  assert (!calls=[]);
  S.release o;
  put cells.(0) 9; S.stabilize g;
  assert (!calls=[])

let () =
  reset ();
  let g = S.group () and r = S.create ~clock:(n "pair-clock") in
  let x = S.input r 2 and y = S.input r 10 in
  let d = S.map (S.watch x) ~f:(fun i -> 2*i) in
  let a = S.map d ~f:succ and b = S.map2 d (S.watch y) ~f:( + ) in
  rejects (fun () -> S.pair ~left:(n "a") ~right:(n "a") a b);
  let l,h = S.pair ~left:(n "a") ~right:(n "b") a b in
  let count k = assert (S.evaluations r = k) in
  let u = S.observe g l in
  assert (S.value u=5); count 3;
  let v = S.observe g h in
  assert (S.value v=14); count 5;
  S.set x 3; S.stabilize g;
  assert (S.value u=7 && S.value v=16); count 9;
  S.release v;
  S.set y 20; S.stabilize g; count 9;
  S.set x 4; S.stabilize g; count 12;
  let w = S.observe g h in
  assert (S.value w=28); count 14;
  S.release u; S.release w;
  S.set x 5; S.stabilize g; count 14;
  assert (force h=30); count 17;
  assert (force l=11); count 18

let () =
  reset ();
  let r = S.create ~clock:(n "imports") in
  let flag = cell (n "flag") true and x = cell (n "x") 1 in
  let y = cell (n "y") 7 in
  let a = S.import r (fun () -> get (if get flag then x else y)) in
  let l,h = S.pair ~left:(n "left") ~right:(n "right") a (S.map a ~f:succ) in
  assert (force h=2 && force l=1);
  put flag false;
  assert (force l=7 && force h=8);
  put y 9;
  assert (force h=10 && force l=9);
  let k = S.evaluations r in
  put x 11;
  assert (force l=9 && force h=10 && S.evaluations r=k)

let () =
  reset ();
  let r = S.create ~clock:(n "local") and g = S.group () in
  let x = S.input r 2 and y = S.input r 3 in
  let joined = S.map2 (S.watch x) (S.watch y) ~f:( + ) in
  let o = S.observe_local g joined in
  assert (S.value o=5 && S.evaluations r=3);
  S.set x 10; S.set x 4; S.set y 8;
  assert (S.value o=12 && S.evaluations r=6);
  S.stabilize g; assert (S.evaluations r=6);
  rejects (fun () -> S.thunk ~name:(n "sealed") joined);
  S.release o; S.set x 1; S.stabilize g;
  assert (S.evaluations r=6);
  rejects (fun () -> S.value o);
  let imports = S.create ~clock:(n "nonlocal") in
  let z = S.import imports (fun () -> 42) in
  rejects (fun () -> S.observe_local g z);
  assert (force (S.thunk ~name:(n "still-open") z)=42)

let () =
  (* Cross word boundaries, add work back into the current word, and
     reach a high join both directly and through a longer dirty path. *)
  Stdlib.List.iter (fun depth ->
    reset ();
    let r = S.create ~clock:(n "levels") in
    let x = S.input r 0 and y = S.input r 0 in
    let rec chain i node =
      if i=0 then node else chain (i-1) (S.map node ~f:succ) in
    let z = S.map2 (chain depth (S.watch x)) (S.watch y) ~f:( + ) in
    let output = S.thunk ~name:(n "sum") z in
    assert (force output=depth);
    let before = S.evaluations r in
    S.set y 3;
    assert (force output=depth+3 && S.evaluations r=before+2);
    S.set x 1; S.set y 6;
    assert (force output=depth+7 && S.evaluations r=before+depth+5);
    S.set y 9; assert (force output=depth+10)
  ) [0;1;14;15;16;17;30;31;32;63;64;255;600]

let () =
  reset ();
  let r = S.create ~clock:(n "deferred") and g = S.group () in
  let input = S.input r 1 in
  let t = S.map (S.watch input) ~f:(fun x -> x * 2) in
  let root,o = S.observe_export g ~name:(n "exported") t in
  let user = thunk (n "outer") (fun () -> 1 + force root) () in
  S.set input 2; S.stabilize g;
  assert (S.value o=4 && force user=5 && S.evaluations r=4);
  S.set input 3; S.stabilize g;
  S.set input 4; S.stabilize g;
  assert (force user=9 && S.evaluations r=8);
  S.set input 5;
  assert (force user=11 && S.value o=10 && S.evaluations r=10);
  S.set input 6; S.set input 5; S.stabilize g;
  assert (force user=11);
  S.release o; S.set input 7;
  assert (force user=15)

let () =
  (* One arm reaches the join through unary maps before the other
     input has run. Never use that arm's height as the frontier. *)
  Stdlib.List.iter (fun reverse ->
    reset ();
    let r = S.create ~clock:(n "fork") in
    let a = S.input r 1 and b = S.input r 2 in
    let left = S.map (S.map (S.watch a) ~f:succ) ~f:succ in
    let right = S.map (S.watch b) ~f:(fun x -> x*10) in
    let calls = ref [] in
    let out = S.map2 left right ~f:(fun x y ->
      calls := (x,y):: !calls; x+y) in
    let t = S.thunk ~name:(n "fork-out") out in
    assert (force t=23);
    if reverse then (S.set a 4; S.set b 7) else (S.set b 7; S.set a 4);
    assert (force t=76 && !calls=[(6,70); (3,20)]);
    S.set a 5;
    assert (force t=77 && S.evaluations r=16)
  ) [false;true]

let () =
  reset ();
  let r = S.create ~clock:(n "same-input") in
  let x = S.input r 2 in
  let y = S.map (S.watch x) ~f:(fun n -> n mod 2) in
  let out = S.map2 y y ~f:( + ) in
  let t = S.thunk ~name:(n "duplicate") out in
  assert (force t=0);
  S.set x 4; assert (force t=0 && S.evaluations r=5);
  S.set x 5; assert (force t=2 && S.evaluations r=8)

let () =
  reset ();
  let r = S.create ~clock:(n "multi") in
  let x = S.input r 2 and y = S.input r 3 in
  let a = S.watch x and b = S.watch y in
  let l = S.map a ~f:succ and h = S.map2 a b ~f:( * ) in
  let calls = ref [] in
  let z = S.map2 l h ~f:(fun m n -> calls := (m,n):: !calls; m+n) in
  let root = S.thunk ~name:(n "multi-out") (S.all [a;z;a;l;z]) in
  assert (force root=[2;9;2;3;9]);
  S.set x 4; assert (force root=[4;17;4;5;17]);
  S.set y 5; S.set x 6; assert (force root=[6;37;6;7;37]);
  S.set x 7; S.set y 8; assert (force root=[7;64;7;8;64]);
  assert (!calls=[(8,56);(7,30);(5,12);(3,6)]);
  assert (S.evaluations r=23)

let () =
  reset ();
  let r = S.create ~clock:(n "reuse") in
  let inputs = Array.init 96 (S.input r) in
  let expected = Array.init 96 Fun.id in
  let plus = Array.map (fun v -> S.map (S.watch v) ~f:succ) inputs in
  let root = S.thunk ~name:(n "repeated-batches")
      (S.all (Array.to_list plus)) in
  ignore (force root);
  for batch=1 to 200 do
    let n = if batch mod 2=0 then 96 else batch mod 7 + 1 in
    let before = S.evaluations r in
    for i=0 to n-1 do
      let idx=(i+batch) mod 96 in
      S.set inputs.(idx) (-batch);
      expected.(idx) <- batch+100;
      S.set inputs.(idx) expected.(idx)
    done;
    assert (force root = Array.to_list (Array.map succ expected));
    assert (S.evaluations r=before+2*n+1)
  done

let () =
  (* A single edit overflows the buffer during dispatch. All the maps
     are unary, but their successors must wait in the queue. *)
  reset ();
  let r = S.create ~clock:(n "spill") in
  let x = S.input r 0 in
  let arms = Array.init 48 (fun i ->
    let a = S.map (S.watch x) ~f:(fun v -> v+i) in
    S.map a ~f:(fun v -> 2*v)) in
  let y = S.input r 1 in
  let result = S.map2 (S.all (Array.to_list arms)) (S.watch y)
      ~f:(fun values v -> Stdlib.List.fold_left ( + ) v values) in
  let g = S.group () in
  let o = S.observe_local g result in
  for i=1 to 20 do
    let base = S.evaluations r in
    S.set x i;
    assert (S.value o=96*i+2256+i && S.evaluations r=base+99);
    S.set y (i+1);
    assert (S.value o=96*i+2256+i+1 && S.evaluations r=base+101)
  done

(* Candidate portable observer contract. Compare with a hand-written demand
   script, independent of group bookkeeping, at every operation boundary. *)
let replay_groups ~automatic ~reverse =
  set_mode History;
  let flag = cell (n "branch") true in
  let x = cell (n "left-input") 2 in
  let y = cell (n "right-input") 2 in
  let pick = thunk (n "pick-input") (fun () -> get (if get flag then x else y)) () in
  let left = thunk (n "left-root") (fun () -> force pick + 1) () in
  let right = thunk (n "right-root") (fun () -> force pick * 2) () in
  let a,b = if reverse then right,left else left,right in
  let expect v = if reverse then 2*v,v+1 else v+1,2*v in
  let trace = ref [] in
  let mark () = trace := History.to_json (history ()) :: !trace in
  let g = S.group () and h = S.group () in
  let register group root =
    let o = if automatic then Some (S.observe group root)
      else (ignore (force root); None) in
    mark (); o in
  let read o root expected =
    let actual = match o with Some obs -> S.value obs | None -> force root in
    assert (actual=expected); mark () in
  let drop o = Option.iter S.release o; mark () in
  let batch group roots =
    if automatic then S.stabilize group
    else Stdlib.List.iter (fun t -> ignore (force t)) roots;
    mark () in
  batch g [];
  let first = register g a in
  let second = register g b in
  let duplicate = register g a in
  let other = register h b in
  batch g [a;b;a];
  put x 4; put x 2; put flag false;
  batch g [a;b;a];
  let u,v = expect 2 in
  read first a u; read second b v;
  put x 9; batch h [b];
  put y 5;
  let u,v = expect 5 in
  read duplicate a u;
  assert (force b=v); mark ();
  batch g [a;b;a];
  drop first; drop first;
  Option.iter (fun o -> rejects (fun () -> S.value o)) first;
  mark ();
  put y 7;
  batch g [b;a];
  drop second; drop duplicate;
  put y 8;
  batch g [];
  batch h [b];
  let _,v = expect 8 in
  read other b v;
  drop other;
  put y 10; batch h [];
  let u10,_ = expect 10 in
  assert (force a=u10); mark ();
  let again = register g a in
  read again a u10;
  drop again;
  Stdlib.List.rev !trace

let () =
  Stdlib.List.iter (fun reverse ->
    let manual = replay_groups ~automatic:false ~reverse in
    let observed = replay_groups ~automatic:true ~reverse in
    Stdlib.List.iteri (fun i (a,b) ->
      if a<>b then failwith (Printf.sprintf "Standing history differs at step %d" i))
      (Stdlib.List.combine manual observed))
    [false;true];
  reset ();
  let g = S.group () in
  let t = thunk (n "session-root") Fun.id 3 in
  let o = S.observe g t in
  scratch (fun () ->
    rejects (fun () -> S.stabilize g);
    rejects (fun () -> S.release o);
    rejects (fun () -> S.value o));
  assert (S.value o=3);
  reset ();
  rejects (fun () -> S.stabilize g);
  rejects (fun () -> S.release o);
  rejects (fun () -> S.value o)

let () =
  reset ();
  let r = S.create ~clock:(n "direct-clock") and g = S.group () in
  let x = S.input r 1 in
  let read,o = S.observe_reader g (S.map (S.watch x) ~f:(fun v -> 2*v)) in
  let a = thunk (n "direct-a") (fun () -> read () + 1) () in
  let b = thunk (n "direct-b") (fun () -> read () + 2) () in
  assert (force a=3 && force b=4);
  S.set x 2;
  assert (force a=5 && S.value o=4 && S.evaluations r=4);
  S.set x 3; S.stabilize g;
  S.set x 4; S.stabilize g;
  assert (force b=10 && force a=9 && S.evaluations r=8);
  S.set x 5; S.set x 4; S.stabilize g;
  assert (force a=9 && force b=10);
  S.release o; S.set x 6;
  assert (force b=14 && force a=13);
  reset ();
  rejects (fun () -> ignore (read ()))

let () =
  reset ();
  let g = S.group () in
  let r = S.create ~clock:(n "batch-clock") in
  let x = S.input r 1 and y = S.input r 2 in
  let a = S.map (S.watch x) ~f:succ in
  let b = S.map2 a (S.watch y) ~f:( + ) in
  let other = S.create ~clock:(n "other-clock") in
  let z = S.watch (S.input other 0) in
  rejects (fun () -> S.observe_batch g [||]);
  rejects (fun () -> S.observe_batch g [|a;z|]);
  let outputs = [|a;b;a|] in
  let handle, get = S.observe_batch g outputs in
  outputs.(0) <- z;
  assert (get 0=2 && get 1=4 && get 2=2 && S.evaluations r=4);
  S.set x 4; S.set y 9; S.stabilize g;
  assert (S.evaluations r=8 && get 1=14);
  S.set y 8;
  assert (get 1=13 && get 0=5 && S.evaluations r=10);
  S.stabilize g;
  assert (S.evaluations r=10);
  S.release handle; S.release handle;
  S.set x 7; S.stabilize g;
  assert (S.evaluations r=10);
  rejects (fun () -> get 0);
  let imported = S.import other (fun () -> 0) in
  rejects (fun () -> S.observe_batch g [|imported|])

let () =
  reset ();
  let g = S.group () and r = S.create ~clock:(n "indexed") in
  let x = S.input r 2 and y = S.input r 7 in
  let h, get, read = S.observe_batch_reader g
    [|S.watch x; S.map2 (S.watch x) (S.watch y) ~f:( + )|] in
  let a = thunk (n "panel-a") (fun () -> read 0) () in
  let b = thunk (n "panel-b") (fun () -> read 1) () in
  assert (force a=2 && force b=9);
  S.set x 4; assert (force a=4);
  S.set y 3; S.stabilize g;
  assert (get 1=7 && force b=7);
  S.release h; S.set x 5; S.stabilize g;
  rejects (fun () -> get 0);
  assert (force b=8 && force a=5)
