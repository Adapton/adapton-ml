open Replay
open Adapton
module T=Level_tree
type point={id:int;x:int;y:int;mark:bool}
type block=point array * int
type quad=Bucket of int * point array | Fork of quad array
type node=Points of point array | Children of node cell option array
let vacant=Bucket(0,[||])
let quadrant bit p=((p.x lsr bit) land 1)+2*((p.y lsr bit) land 1)
let split bit xs =
 let buf=Array.init 4(fun _->Dynarray.create()) in
 Array.iter(fun p->Dynarray.add_last buf.(quadrant bit p) p)xs;
 Array.map Dynarray.to_array buf
let marked xs=Array.fold_left(fun s p->if p.mark then s+1 else s)0 xs
let rec classify bit xs =
 let m=marked xs in
 if Array.length xs=0 then vacant else if m<2 || bit<0 then Bucket(m,xs)
 else Fork(Array.map(classify(bit-1))(split bit xs))
let active (a,skip)=
 if skip<0 then a else Array.init(Array.length a-1)(fun i->a.(if i<skip then i else i+1))
let leaf _ b=classify 15 (active b)
let children bit=function
 |Fork a->a
 |Bucket(_,xs)->Array.map(fun a->Bucket(marked a,a))(split bit xs)
let rec join (path,bit,a,b)=match a,b with
 |Bucket(_, [||]),t|t,Bucket(_, [||])->t
 |Bucket(i,x),Bucket(j,y) when i+j<2 || bit<0->Bucket(i+j,Array.append x y)
 |_->let l=children bit a and r=children bit b in
  Fork(Array.init 4(fun j->
   match l.(j),r.(j) with Bucket(_, [||]),t|t,Bucket(_, [||])->t|_->
   let p=path^string_of_int j in
   memo (Symbol.text p) join (p,bit-1,l.(j),r.(j))))
let combine gap l r=within_space (Symbol.tag gap "join")(fun()->join ("J",15,l,r))
(* Outer construction from K-cut blocks, with a direct handle per ID. *)
type source=Chunk of Symbol.t*point array|Pair of Symbol.t*source*source
let source keys points k =
 let starts=Dynarray.create()in
 Array.iteri(fun i s->if i=0 || Symbol.whole_level s>=k then Dynarray.add_last starts i) keys;
 let len=Dynarray.length starts in
 let at i=if i=len then Array.length keys else Dynarray.get starts i in
 let rec go lo hi=if hi=lo+1 then Chunk(keys.(at lo),Array.sub points (at lo) (at hi-at lo))
 else (let m=ref(lo+1)in
 for i=lo+2 to hi-1 do if Symbol.level keys.(at i)>Symbol.level keys.(at !m)then m:=i done;
 Pair(keys.(at !m),go lo !m,go !m hi))in go 0 len
(* Replace only the final join and publisher. The two partial reductions
   remain private. Each live output path has exactly one writer. *)
let rec finish (path,bit,a,b)=
 let branch l r =
  Children(Array.init 4(fun i->match l.(i),r.(i) with
   |Bucket(_, [||]),Bucket(_, [||])->None
   |u,v->let p=path^string_of_int i in
      Some(memo(Symbol.text("emit-"^p))finish(p,bit-1,u,v)))) in
 let node=match a,b with
 |Bucket(_, [||]),Bucket(_,ps)|Bucket(_,ps),Bucket(_, [||])->Points ps
 |Bucket(_, [||]),Fork cs|Fork cs,Bucket(_, [||])->branch cs (Array.make 4 vacant)
 |Bucket(i,x),Bucket(j,y) when i+j<2||bit<0->Points(Array.append x y)
 |_->branch (children bit a) (children bit b) in
 cell(Symbol.text path)node
let build tree=match get tree with
 |T.Binary{symbol;left;right;_}->
   let side name t=memo(Symbol.call(Symbol.text name)symbol) T.reduce_side (t,vacant,leaf,combine)in
   let l=side "recLeft" left in
   let r=side "recRight" right in finish("Q",15,l,r)
 |T.Element(s,b)->finish("Q",15,leaf s b,vacant)
 |T.Empty->finish("Q",15,vacant,vacant)
let incremental n src =
 let owner=Array.make n None in
 let rec input=function
 |Chunk(s,xs)->
   let c=cell(Symbol.tag s "items")(T.Element(s,(xs,-1)))in
   Array.iteri(fun i p->owner.(p.id)<-Some(c,s,xs,i))xs;c
 |Pair(symbol,a,b)->let left=input a in let right=input b in
   cell(Symbol.tag symbol "fork")(T.Binary{left;right;symbol;level=Symbol.level symbol})in
 let tree=input src in
 let root=thunk(Symbol.text "index")build tree in
 let edit id remove=let c,s,xs,i=Option.get owner.(id)in
  put c (T.Element(s,(xs,if remove then i else -1))) in
 edit,(fun()->force root),tree
let rec export c=match Option.get(peek c)with
 |Points xs->Bucket(marked xs,xs)
 |Children cs->Fork(Array.map(function None->vacant|Some c->export c)cs)
module R=Stdlib.Random.State
module L=Stdlib.List
let generate n k seed =
 let rng=R.make [|seed|] and edits=R.make[|seed;71|] in
 let groups=R.make[|seed;819|] in
 let keys=Array.init n Symbol.nat in
 let points=Array.mapi(fun id s->let x=R.int rng 65536 in let y=R.int rng 65536 in
  let x,y=if case="uniform" then x,y else (let j=R.int groups 8 in 6731+15911*(j mod 4)+x/16,15403+31777*(j/4)+y/16) in
  {id;x;y;mark=Symbol.whole_level(Symbol.tag s "spatial")>=k})keys in
 let ids=Array.init n Fun.id in
 let schedule=Array.init(min 64 n)(fun i->let j=i+R.int edits(n-i)in
  let u=ids.(j)in ids.(j)<-ids.(i);u)in
 keys,points,schedule
let fresh n src =
 let owner=Array.make n None and first=ref None and len=ref n in
 let rec prep=function
 |Chunk(_,xs)->let slot=ref(-1)in first:=Some xs.(0);
   Array.iteri(fun i p->owner.(p.id)<-Some(slot,i))xs;
   (fun buf offset->
    let m=Array.length xs in
    if !slot<0 then (Array.blit xs 0 buf offset m;offset+m)
    else (Array.blit xs 0 buf offset !slot;
      Array.blit xs (!slot+1) buf (offset+ !slot) (m- !slot-1);offset+m-1))
 |Pair(_,a,b)->let l=prep a and r=prep b in fun buf offset->r buf (l buf offset) in
 let gather=prep src in
 (fun id remove->let s,i=Option.get owner.(id)in len:=(if remove then n-1 else n);s:=if remove then i else -1),
 (fun()->let buf=Array.make !len (Option.get !first)in let actual=gather buf 0 in assert(actual= !len);classify 15 buf)

(* One private memo table per binary join. Keep only the last argument
   pair per path. Reuse is safe because partial quadtrees are immutable. *)
let same a b =
 a==b || (client="structural" && Stdlib.compare a b=0)
let cached compute =
 let table=Hashtbl.create 8 in
 let rec call path bit a b =
   match Hashtbl.find_opt table path with
   | Some(x,y,r) when same x a && same y b -> r
   | _ -> let r=compute call path bit a b in
          Hashtbl.replace table path (a,b,r); r
 in call "" 15

let merge recur path bit a b=match a,b with
 | Bucket(_, [||]),t|t,Bucket(_, [||])->t
 | Bucket(i,x),Bucket(j,y) when i+j<2 || bit<0->Bucket(i+j,Array.append x y)
 | _->let l=children bit a and r=children bit b in
   Fork(Array.init 4(fun j->match l.(j),r.(j) with
    | Bucket(_, [||]),t|t,Bucket(_, [||])->t
    | x,y->recur (path^string_of_int j) (bit-1) x y))

type output=Items of point array | Nodes of output option array
let fused recur path bit a b =
 let branch l r=Nodes(Array.init 4(fun j->match l.(j),r.(j) with
   | Bucket(_, [||]),Bucket(_, [||])->None
   | x,y->Some(recur (path^string_of_int j) (bit-1) x y))) in
 match a,b with
 | Bucket(_, [||]),Bucket(_,ps)|Bucket(_,ps),Bucket(_, [||])->Items ps
 | Bucket(_, [||]),Fork cs|Fork cs,Bucket(_, [||])->branch cs (Array.make 4 vacant)
 | Bucket(i,x),Bucket(j,y) when i+j<2||bit<0->Items(Array.append x y)
 | _->branch (children bit a) (children bit b)
let rec unpack=function
 | Items xs->Bucket(marked xs,xs)
 | Nodes cs->Fork(Array.map(function None->vacant|Some c->unpack c)cs)

let peer src =
 let owner=Array.make n None in
 let rec reduce=function
 | Chunk(s,xs)->
   let v=I.Var.create (-1) in
   Array.iteri(fun i p->owner.(p.id)<-Some(v,i))xs;
   I.map (I.Var.watch v) ~f:(fun i->leaf s (xs,i))
 | Pair(_,a,b)->I.map2 (reduce a) (reduce b) ~f:(cached merge) in
 let root=match src with
 | Pair(_,a,b)->I.map2 (reduce a) (reduce b) ~f:(cached fused)
 | Chunk _->I.map2 (reduce src) (I.const vacant) ~f:(cached fused) in
 let edit id remove=let v,i=Option.get owner.(id) in
   I.Var.set v (if remove then i else -1) in
 edit,observe root

let () =
 let k=9 in
 let keys,points,schedule=generate n k seed in
 let clock=start () in
 let src=source keys points k in
 let trial (edit,ask) inspect =
   let verify step answer =
     let omit=if step mod 2=1 then schedule.((step-1)/2) else -1 in
     assert(inspect answer=classify 15 (active(points,omit))) in
   Replay.run clock 128 (fun i->edit schedule.(i)) ask verify in
 match client with
 | "adapton"->let f,g,_=incremental n src in trial (f,g) export
 | "peer" | "structural"->trial (peer src) unpack
 | "fresh"->trial (fresh n src) Fun.id
 | _->invalid_arg client
