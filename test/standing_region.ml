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
