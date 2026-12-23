open Sorts
let () =
 let base=Array.init 4 (fun i->Symbol.nat (i+1),[|8;2;5;9|].(i)) in
 let b={base;updates=[0,3;3,7;0,4]} in
 let xs=ref [] in
 iter_leaf b (fun i (s,x) -> assert (s==fst base.(i));xs:=x:: !xs);
 assert (Stdlib.List.rev !xs=[3;2;5;7]);
 assert (Array.map snd base=[|8;2;5;9|])
