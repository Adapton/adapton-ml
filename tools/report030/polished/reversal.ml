(* One immutable array per symbol chunk, with one optional missing slot.
   The identity of the chunk survives even when its first item is absent. *)
open Adapton
module T=Level_tree
module L=Stdlib.List
type item = (int * int) * Symbol.t
type block = int * item array
let reverse (missing,a) =
 let n=Array.length a in
 Array.init (if missing<0 then n else n-1) (fun i->
  let j=n-1-i in a.(if missing>=0 && j<=missing then j-1 else j))
let leaf name b =
 let chunk=reverse b in
 if Array.length chunk=0 then None
 else Some {T.chunk;name;next=thunk_at List_tree.nil_name}
let fork s l r=List_tree.stream_binary s r l
let convert h=within_space (Symbol.text "input") (fun()->T.from_list (get h))
let produce tree=match force tree with None->None|Some t->T.reduce t None leaf fork
let demand stream=T.chunk_stream_tree (force stream)
let incremental chunks =
 ignore(List_tree.make_nil());
 let h=cell(Symbol.text "head")(List.of_array chunks) in
 let cells=Array.mapi(fun j _->if j=0 then h else cell_at(fst chunks.(j-1)))chunks in
 let tree=thunk(Symbol.text "tree")convert h in
 let stream=thunk(Symbol.text "reverse")produce tree in
 let root=thunk(Symbol.text "output")demand stream in
 let edit j offset=
   let c=cells.(j)in let x=Option.get(Option.get(peek c))in
   put c (Some {x with element=(offset,snd x.element)}) in
 let ask ()=ignore(force root)in
 let inspect ()=
  let rec check t=match Option.get(peek t) with
   | T.Empty->assert false
   | T.Element(s,(_,a))->assert(Symbol.equal s(snd a.(0)));1
   | T.Binary{left;right;_}->check left+check right in
  assert(check(Option.get(Option.get(peek_thunk tree)))=Array.length chunks);
  let rec walk t=match Option.get(peek t) with
   | T.Empty->assert false
   | T.Element(s,a)->[s,a]
   | T.Binary{left;right;_}->walk left @ walk right in
  let rec read h=match Option.get(peek_thunk h) with
   |None->[]|Some c->(c.T.name,c.chunk)::read c.next in
  let ys=read stream in assert(ys=walk(Option.get(Option.get(peek_thunk root))));ys in
 edit,ask,inspect
let plain chunks =
 let cells=Array.map(fun (s,b)->s,ref b)chunks in
 let input=Array.to_list cells and output=ref [] in
 let edit j offset=let c=snd cells.(j)in c:=(offset,snd !c) in
 let ask ()=output:=L.fold_left(fun acc(s,b)->
  let xs=reverse !b in if Array.length xs=0 then acc else (s,xs)::acc) [] input in
 edit,ask,(fun()-> !output)
module I = Incremental.Make ()
type output = Empty | Chunk of Symbol.t * item array | Node of output * output
let peer chunks =
  let vars=Array.map (fun (_,b)-> I.Var.create b) chunks in
  let rec make a b =
    if b-a=1 then
      I.map (I.Var.watch vars.(a)) ~f:(fun block->
        let r=reverse block in
        if Array.length r=0 then Empty else Chunk(fst chunks.(a),r))
    else let mid=(a+b)/2 in
      I.map2 (make mid b) (make a mid) ~f:(fun r l->
        match r,l with Empty,v | v,Empty -> v | _ -> Node(r,l)) in
  let root=I.observe (make 0 (Array.length chunks)) in
  let edit j x=I.Var.set vars.(j) (x,snd(snd chunks.(j))) in
  let ask ()=I.stabilize (); ignore(I.Observer.value_exn root) in
  let rec walk t acc=match t with
    | Empty -> acc | Chunk(s,b) -> (s,b)::acc
    | Node(r,l) -> walk r (walk l acc) in
  edit,ask,(fun () -> walk (I.Observer.value_exn root) [])

let trial mode n k seed rep inc =
 let raw=Array.mapi(fun i (_,x)->(i,x),Symbol.nat i)(Random.generate_random_input seed n) in
 let rng=Stdlib.Random.State.make[|seed;71|]in
 let ids=Array.init n Fun.id in
 let positions=Array.init 64(fun i->let j=i+Stdlib.Random.State.int rng(n-i)in
  let p=ids.(j)in ids.(j)<-ids.(i);p)in
 set_mode Timing;Gc.full_major();
 let times=Array.make 129 0. in
 let start=Sys.time()in
 let owner=Array.make n (0,0) and blocks=ref [] and first=ref 0 and count=ref 0 in
 for j=1 to n do
  if j=n || T.chunk_boundary(snd raw.(j)) k then (
   let a=Array.sub raw !first (j- !first)in
   Array.iteri(fun i _->owner.(!first+i)<-(!count,i))a;
   blocks:=(snd a.(0),(-1,a)):: !blocks;incr count;first:=j)
 done;
 let chunks=Array.of_list(L.rev !blocks)in
 let edit,ask,inspect=(if Sys.argv.(5)="peer" then peer else if inc then incremental else plain) chunks in
 for e=0 to 128 do
  let p=if e=0 then -1 else positions.((e-1)/2)in
  if e>0 then(let j,i=owner.(p)in edit j(if e mod 2=1 then i else -1));
  ask();times.(e)<-(Sys.time()-.start)*.1e6;
  if mode="check" then (
   let ys=inspect()in
   let active=Array.to_list raw |> L.filter(fun ((i,_),_)->e mod 2=0||i<>p) |> L.rev in
   assert(Array.to_list(Array.concat(L.map snd ys))=active);
   let expected=Array.to_list chunks |> L.rev |> L.filter_map(fun(s,(_,a))->
    let m=Array.length a in
    let len=if e mod 2=1&&Symbol.equal s(fst chunks.(fst owner.(p)))then m-1 else m in
    if len=0 then None else Some(s,len))in
   assert(L.map(fun(s,a)->s,Array.length a)ys=expected))
 done;
 if mode="time" then (
  Printf.printf "%d,%d,%d,%d,%b,%d,%d" n k seed rep inc !count
   (Array.fold_left(fun m (_,(_,a))->max m(Array.length a))0 chunks);
  Array.iter(Printf.printf ",%.0f")times;print_newline())

let () =
  let arg i=int_of_string Sys.argv.(i) in
  trial Sys.argv.(1) (arg 2) 10 (arg 3) (arg 4) (Sys.argv.(5)="adapton")
