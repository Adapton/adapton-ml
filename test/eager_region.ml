open Adapton
module E = Eager
let n = Symbol.text
let rejects f = match f () with exception Invalid_argument _ -> () | _ -> assert false

let () =
  let g = E.group () in
  let flag = cell (n "guard") true in
  let x = cell (n "x") 1 and y = cell (n "y") 9 in
  let pick = thunk (n "pick") (fun () -> get (if get flag then x else y)) () in
  let r = E.create ~clock:(n "clock") in
  let a = E.input r 2 in
  let b = E.import r (fun () -> force pick) in
  ignore (E.import r (fun () -> failwith "unused input"));
  let left = E.map (E.watch a) ~f:(fun i -> i mod 2) in
  let right = E.map2 (E.watch a) b ~f:( + ) in
  let result = E.map2 left right ~f:(fun i j -> i,j) in
  assert (E.height result=2);
  let out = E.thunk ~name:(n "out") result in
  let root = thunk (n "ordinary") (fun () -> snd (force out)) () in
  let first = E.observe g out and second = E.observe g out in
  assert (E.evaluations r=5 && force root=3);
  E.set a 4; E.set a 5; put x 7;
  E.stabilize g;
  assert (E.evaluations r=10 && E.value first=(1,12) && force root=12);
  E.release first; E.release first;
  put flag false;
  E.stabilize g;
  assert (E.value second=(1,14));
  let before = E.evaluations r in
  put x 8; E.stabilize g;
  assert (E.evaluations r=before);
  E.release second;
  E.set a 18; E.stabilize g;
  assert (E.evaluations r=before && force root=27);
  rejects (fun () -> E.value second);
  rejects (fun () -> E.input r 1);
  let r2 = E.create ~clock:(n "clock2") in
  let k = E.input r2 0 in
  rejects (fun () -> E.map2 (E.watch k) b ~f:( + ));
  let even = E.map (E.watch k) ~f:(fun i -> i mod 2) in
  let z = E.thunk ~name:(n "z") (E.map even ~f:succ) in
  let obs = E.observe g z in
  E.set k 2; E.stabilize g;
  assert (E.evaluations r2=5 && E.value obs=1);
  E.set k 3; E.set k 2; E.stabilize g;
  assert (E.evaluations r2=6);
  for i=0 to 200 do
    E.set a i; put flag (i mod 3=0); put y (i+1);
    assert (force root=i+(if i mod 3=0 then 8 else i+1))
  done;
  let r3 = E.create ~clock:(n "clock3") in
  let input = E.input r3 2 in
  let arr = E.map (E.watch input) ~f:(fun i -> [|i mod 2|]) in
  E.set_equal arr (fun a b -> a=b);
  let bundle = E.all [arr;arr] in
  let shared = E.thunk ~name:(n "bundle") bundle in
  let answer = force shared in
  E.set input 4;
  assert (force shared == answer && E.evaluations r3=5);
  E.set input 5;
  assert (force shared = [[|1|];[|1|]] && E.evaluations r3=8);
  rejects (fun () -> E.set_equal arr (=));
  reset ();
  rejects (fun () -> E.set k 4)
