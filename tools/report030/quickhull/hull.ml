module I = Incremental.Make ()
open Adapton
module Random = Stdlib.Random
open Level_tree
module L=Stdlib.List
let seed=int_of_string Sys.argv.(1)
let n=int_of_string Sys.argv.(2)
let scenario=Sys.argv.(3)
let k=int_of_string Sys.argv.(4)
let edits=32
let rng=Random.State.make [|seed|]
(* Point identity is independent of coordinate and encounter order. *)
let tau=2.*.Float.pi
let random ()=Random.State.float rng 1.
let round x=int_of_float(Float.round x)
let phase=random()
let cloud=Array.init n(fun i->
 let a=tau*.(if scenario="circle"then
    phase+.(float i+.0.15+.0.70*.random())/.float n else random())in
 let radius=match scenario with
 |"gaussian"->100000000.*.sqrt(-2.*.log(1.-.random()))
 |"disk"->500000000.*.sqrt(random())
 |"circle"->10000000000000.
 |_->invalid_arg scenario in
 let x=round(radius*.cos a) and y=round(radius*.sin a) in
 assert(scenario="circle" || abs x<=700000000 && abs y<=700000000);x,y)
let swap a b=let v=cloud.(a)in cloud.(a)<-cloud.(b);cloud.(b)<-v
let ()=
 for i=n-1 downto 1 do swap i (Random.State.int rng(i+1)) done;
 let extreme op=let j=ref 0 in
   for i=1 to n-1 do if op cloud.(i) cloud.(!j) then j:=i done;!j in
 swap 0(extreme (<));swap(n-1)(extreme (>))
let xs=Array.map fst cloud and initial=Array.map snd cloud
let active=Array.make n true
let changes=
 let gen=Random.State.make[|seed;17|] in
 let pool=Array.init(n-2)(fun i->i+1)in
 Array.init (edits/2)(fun i->let j=i+Random.State.int gen(n-2-i)in
 let x=pool.(j)in pool.(j)<-pool.(i);x)

let height_level=k
let names=Array.init n Symbol.nat
let boundary i=Symbol.whole_level names.(i)>=k
let det u v w z = float u *. float v -. float w *. float z
let cross (x,y) (u,v) (i,j)=det (xs.(u)-xs.(x)) (j-y) (v-y) (xs.(i)-xs.(x))
let turn a b c=cross (a,initial.(a))(b,initial.(b))(c,initial.(c))
let before i j=xs.(i)<xs.(j)||xs.(i)=xs.(j)&&initial.(i)<initial.(j)
let policy=Sys.argv.(5)
let isolated=policy="isolate"
let mode=Sys.argv.(6)
let fresh ys =
 let pt i=i,ys.(i) in
 let rec go a b xs rest=match xs with
 |[]->rest
 |first::others->
   let p=L.fold_left(fun p q->if cross a b q>cross a b p then q else p) first others in
   let l=ref [] and r=ref [] in
   L.iter(fun q->if cross a p q>0. then l:=q:: !l
       else if cross p b q>0. then r:=q:: !r) xs;
   go a p (L.rev !l) (p::go p b (L.rev !r) rest) in
 let a=pt 0 and b=pt(n-1) and l=ref [] and r=ref [] in
 for i=n-2 downto 1 do
   if active.(i) then let p=pt i in let z=cross a b p in
   if z>0. then l:=p:: !l else if z<0. then r:=p:: !r
 done;
 a::go a b !l (b::go b a !r [a])

(* A persistent candidate tree. Retain each input split when both sides survive.
   Contract unary gaps. No recursive subproblem returns a hull. *)
type candidates = E | Block of int array | Fork of candidates * candidates
let join l r=match l,r with E,t|t,E->t|_->Fork(l,r)
let owner=Array.make n 0
let slots:(int*bool) list cell array ref=ref [||]
let input_with init=
 let ranges=ref [] and lo=ref 1 in
 for i=2 to n-1 do
  if i=n-1 || boundary i then(ranges:=(!lo,i):: !ranges;lo:=i)
 done;
 let ranges=Array.of_list(L.rev !ranges)in
 init ranges;
 let len=Array.length ranges in
 let rec tree lo hi depth=
  if hi=lo+1 then let l,r=ranges.(lo)in Block(Array.init(r-l)((+)l)),depth
  else(
    let gap=ref(lo+1)in
    for j=lo+2 to hi-1 do
     if Symbol.level names.(fst ranges.(j))>=Symbol.level names.(fst ranges.(!gap))then gap:=j
    done;
    let a,x=tree lo !gap(depth+1)in let b,y=tree !gap hi(depth+1)in Fork(a,b),max x y)in
 let t,depth=tree 0 len 0 in
 t,len,Array.fold_left(fun m(l,r)->max m(r-l))0 ranges,depth

let make_input ()=input_with(fun ranges->
 slots:=Array.mapi(fun j(l,r)->Array.fill owner l (r-l)j;
   cell(Symbol.tag names.(l)"omit")[])ranges)
let rec split a p b skip t=match t with
 |E->E,E
 |Fork(x,y)->let l,r=split a p b skip x in let u,v=split a p b skip y in join l u,join r v
 |Block xs->
   let n=Array.length xs in
   let buf=Array.make n 0 and l=ref 0 and r=ref n in
   Array.iter(fun i->if i<>skip && i<>p then(
     if turn a p i>0. then(buf.(!l)<-i;incr l)
     else if turn p b i>0. then(decr r;buf.(!r)<-i)))xs;
   let left=if !l=0 then E else if !l=n then t else Block(Array.sub buf 0 !l)in
   let right=if !r=n then E else if !r=0 then t else Block(Array.init(n- !r)(fun i->buf.(n-1-i)))in
   left,right
(* With one missing ID, the best two static candidates suffice. Only the
   champion's membership can affect this choice. If absent, no other ID is. *)
let winner a b t=
 let best=ref(-1)and second=ref(-1)and high=ref 0. and low=ref 0. in
 let rec scan=function
 |E->()|Fork(l,r)->scan l;scan r
 |Block xs->Array.iter(fun i->
    let z=turn a b i in
    if z> !high then(second:= !best;low:= !high;best:=i;high:=z)
    else if z> !low then(second:=i;low:=z))xs in
 scan t;let i= !best in assert(i>=0);
 i,!second
let absent i=(get_at !slots.(owner.(i)) [Proj.key i]:bool option)<>None
let plan (a,b,t)=
 let i,second=winner a b t in
 i,second,split a i b (-1) t
let partition a b t=
 match t with
 |Fork _ when isolated ->
   let i,second,pair=memo(Symbol.call names.(a)(Symbol.tag names.(b)"geometry")) plan (a,b,t)in
   if absent i then second,(if second<0 then E,E else split a second b i t)else i,pair
 |_->let i,second=winner a b t in
   let p,skip=if absent i then second,i else i,-1 in
   p,(if p<0 then E,E else split a p b skip t)
let sides t=split 0 (n-1) 0 (-1)t

(* A cons owns its right continuation before the left descent. The next slot
   inside a chunk is private. At a cut the pivot symbol names the suspension. *)
type task = Hull of int*int*candidates | Cons of (int*Symbol.t)*task list
let push a b tree rest=match tree with E->rest|_->Hull(a,b,tree)::rest
let nil ()=None
let rec produce stack=
 let buf=Dynarray.create()in
 let pack next=let chunk=Dynarray.to_array buf in Some{name=snd chunk.(0);chunk;next}in
 let rec advance=function
 |[]->if Dynarray.is_empty buf then None else pack(thunk(Symbol.text "end")nil())
 |Hull(a,b,t)::rest->
    let p,(l,r)=partition a b t in
    if p<0 then advance rest else(

     let mid=Cons((p,names.(p)),push p b r rest)in
     advance(push a p l [mid]))
 |[Cons((_,s)as item,tail)]as todo->
    if not(Dynarray.is_empty buf)&&chunk_boundary s height_level
    then pack(thunk(Symbol.tag s "more")produce todo)
    else(Dynarray.add_last buf item;advance tail)
 |_->assert false
 in advance stack
let start t=
 let b=n-1 in
 let u,l=if isolated then memo(Symbol.text "sides") sides t else sides t in
 let close=Cons((0,Symbol.tag names.(0)"close"),[])in
 let right=Cons((b,names.(b)),push b 0 l [close])in
 produce [Cons((0,names.(0)),push 0 b u [right])]
let demand h=chunk_stream_tree(force h)
let build ()=
 let t,len,longest,depth=make_input()in
 let h=thunk(Symbol.text "head")start t in
 let root=thunk(Symbol.text "demand")demand h in
 (fun i undo->put !slots.(owner.(i))(if undo then [] else [i,true])),(fun()->force root),len,longest,depth

(* Incremental adapter. Each live pivot depends on its omission flag.
   Reuse the same K7 inputs, geometric plans, winners, splits and orientation.
   The result is a tree in clockwise order, traversed only for verification. *)
type output = Tip | Node of output * int * output
let incremental () =
  I.State.set_max_height_allowed I.State.t 8192;
  let vars = ref [||] in
  let t,_,_,_ = input_with (fun ranges ->
    vars := Array.mapi (fun j (l,r) ->
      Array.fill owner l (r-l) j; I.Var.create (-1)) ranges) in
  let inputs = Array.map I.Var.watch !vars in
  let rec side a b = function
    | E -> I.const Tip
    | t ->
      let i,second,pair = plan (a,b,t) in
      let missing = I.map inputs.(owner.(i)) ~f:((=) i) in
      I.bind missing ~f:(fun absent ->
        let p = if absent then second else i in
        if p < 0 then I.const Tip else
        let l,r = if absent then split a p b i t else pair in
        I.map2 (side a p l) (side p b r) ~f:(fun x y -> Node(x,p,y)))
  in
  let u,l=sides t in
  let hull=I.map2 (side 0 (n-1) u) (side (n-1) 0 l)
      ~f:(fun x y -> Node(x,n-1,y)) in
  let edit i undo=I.Var.set !vars.(owner.(i)) (if undo then -1 else i) in
  edit,hull

(* Driver layer. The left endpoint is protected by the polished workload.
   Read its clockwise successor, which is allowed to disappear. *)
let rec successor = function
  | Tip -> assert false
  | Node(Tip,p,_) -> p
  | Node(l,_,_) -> successor l

let rec walk emit = function
  | Tip -> ()
  | Node(l,p,r) -> walk emit l; emit p; walk emit r

let rec walk_adapton emit t = match get t with
  | Empty -> assert false
  | Element(_,chunk) -> Array.iter(fun(i,_)->emit i)chunk
  | Binary{left;right;_} -> walk_adapton emit left;walk_adapton emit right

let successor_adapton t =
  let exception Found of int in
  try walk_adapton (fun i -> if i<>0 then raise (Found i)) t; assert false
  with Found i -> i

let driver=Sys.argv.(8)
let publication=driver="readback"
let run_incremental () =
  let edit,hull=incremental () in
  let root =
    if not publication then I.map hull ~f:(fun h->h,None)
    else (
      let published=I.Var.create (-1) in
      let publisher=I.map hull ~f:(fun h->I.Var.set published (successor h);h) in
      let reader=match policy with
        | "ordered" -> I.map publisher ~f:(fun _->I.Var.latest_value published)
        | "twice" | "watch" -> I.Var.watch published
        | _ -> invalid_arg policy in
      I.map2 publisher reader ~f:(fun h v->h,Some v)) in
  let obs=I.observe root in
  let ask () =
    I.stabilize ();
    if policy="twice" then I.stabilize ();
    I.Observer.value_exn obs in
  edit,ask,(fun emit h->emit 0;walk emit h;emit 0)

let run_adapton () =
  let edit,demand,_,_,_=build () in
  let ask=if not publication then (fun ()->Option.get(demand()),None)
    else (
      let address=Symbol.text "published-successor" in
      let publish=thunk (Symbol.text "publish") (fun ()->
        let t=Option.get(demand()) in
        ignore(cell address (successor_adapton t)); t) () in
      let reader=thunk (Symbol.text "read") (fun ()->get(cell_at address)) () in
      let root=thunk (Symbol.text "answer") (fun ()->
        let t=force publish in t,Some(force reader)) () in
      fun ()->force root) in
  edit,ask,walk_adapton

let run_fresh () =
  let published=ref (-1) in
  let ask ()=
    let h=fresh initial in
    if publication then (published:=fst(L.nth h 1); h,Some !published)
    else h,None in
  (fun i undo->active.(i)<-undo),ask,(fun emit h->L.iter(fun(i,_)->emit i)h)

(* Compare the full ordered boundary to an independent integer monotone chain.
   Deleting a nonvertex or restoring any vertex restores the initial reference. *)
external orient : int array -> int array -> int -> int -> int -> int = "orient" [@@noalloc]
let ()=
 set_mode Timing;
 let order=Array.init n Fun.id in
 Array.sort(fun i j->if before i j then -1 else if before j i then 1 else 0)order;
 let chain upper skip=
  let s=Array.make n 0 and k=ref 0 in
  Array.iter(fun x->if x<>skip then(
   while !k>1 && (let z=orient xs initial s.(!k-2) s.(!k-1) x in if upper then z>=0 else z<=0)do decr k done;
   s.(!k)<-x;incr k))order;Array.sub s 0 !k in
 let u=chain true (-1) and l=chain false (-1)in
 let hull=Array.length u+Array.length l-2 in
 if scenario="circle"then assert(hull=n);
 let boundary=Array.make n false in
 Array.iter(fun i->boundary.(i)<-true)u;Array.iter(fun i->boundary.(i)<-true)l;

 let vertices=Array.of_list(L.filter(fun i->i<>0 && i<>n-1)(Array.to_list u @ Array.to_list l))in
 let picks=match Sys.argv.(7)with
 |"random"->changes
 |"pivot"->let first=Array.fold_left(fun best i->if turn 0 (n-1) i>turn 0 (n-1) best then i else best) vertices.(0) vertices in
    Array.init 16(fun i->if i=0 then first else vertices.(i*Array.length vertices/16))
 |_->assert false in
 if Sys.argv.(9)="target" then (
   assert(u.(1)<>n-1);
   Array.iteri (fun j _->if j mod 2=0 then picks.(j)<-u.(1)) picks);
 let trial make =
   Gc.full_major();
   let now=Mtime_clock.elapsed_ns in
   let total=ref 0L and stale=ref 0 and changed=ref 0 and last=ref (-1) in
   let t=now() in
   let update,ask,inspect=make() in
   let emit skip start =
     let output,read=Sys.opaque_identity (ask()) in
     total:=Int64.add !total (Int64.sub (now()) start);
     if mode="check" then (
       let upper,lower=if skip>=0 && boundary.(skip) then chain true skip,chain false skip else u,l in
       let pos=ref 0 in
       let check i =
         let j= !pos in
         assert(i=(if j<Array.length upper then upper.(j)
                  else lower.(Array.length lower-2-(j-Array.length upper))));
         incr pos in
       inspect check output;
       assert(!pos=Array.length upper+Array.length lower-1);
       let expected=upper.(1) in
       if !last<> -1 && !last<>expected then incr changed;
       if policy="watch" then (
         assert(read=Some !last);
         if read<>Some expected then incr stale)
       else assert(read=(if publication then Some expected else None));
       last:=expected)
     else Printf.printf "%Ld " !total in
   emit (-1) t;
   Array.iter(fun i->for b=0 to 1 do
     let t=now() in update i (b=1); emit (if b=1 then -1 else i) t
   done)picks;
   if mode="check" then Printf.printf "%d %d %d" (1+2*Array.length picks) !changed !stale;
   print_newline() in
 assert(mode="check" || mode="time" && policy<>"watch");
 assert(driver="ordinary" || publication);
 match policy with
 |"fresh" -> trial run_fresh
 |"isolate" -> trial run_adapton
 |"ordinary" |"ordered" |"watch" |"twice" -> trial run_incremental
 |_ -> invalid_arg policy
