open Adapton
open Sorts
module I=Incremental.Make ()

let raw=Array.map(fun(i,x)->Symbol.nat i,x)(Random.generate_random_input seed n)
let edits=
 let a=ref(seed+71) and b=ref(seed+107) and ids=Array.init n Fun.id in
 Array.init 128(fun i->
  a:=Random.next !a;b:=Random.next !b;
  let j=i+ !a mod(n-i)in let p=ids.(j)in ids.(j)<-ids.(i);p,!b mod(137*n))
let packed=Array.mapi(fun i (_,x)->x*n+i) raw
let cuts=Array.to_list (Array.mapi(fun i (s,_)->if LT.boundary k s then Some packed.(i) else None)raw)
 |> Stdlib.List.filter_map Fun.id |> Array.of_list
let checking=Sys.argv.(4)="check"
let lengths=checking && Array.length Sys.argv>6
let ()=if lengths then Printf.eprintf "%d\n" (Array.length cuts + (if LT.boundary k (fst raw.(0)) then 0 else 1))
let ()=set_mode Timing
let gold=Array.copy packed
(* Keep the sweep oracle independent of the merge tree. Each packed key
   includes its unique input slot. Move just the edited key in sorted order. *)
let order=if lengths then Array.copy packed else [||]
let ()=if lengths then Array.sort Int.compare order
let replace old value =
 let lower x =
  let lo=ref 0 and hi=ref n in
  while !lo < !hi do
   let m=(!lo + !hi)/2 in
   if order.(m)<x then lo:=m+1 else hi:=m
  done; !lo in
 let src=lower old and pos=lower value in
 if src=n || order.(src)<>old then failwith "missing oracle key";
 let dst=if pos>src then pos-1 else pos in
 if dst>src then Array.blit order (src+1) order src (dst-src)
 else if dst<src then Array.blit order dst order (dst+1) (src-dst);
 order.(dst)<-value
let ()=Gc.full_major()
let start=Mtime_clock.elapsed_ns ()
let trial edit ask inspect =
 let ts=Array.make 129 0L in
 for i=0 to 128 do
  if i>0 then (let p,x=edits.(i-1) in edit p x);
  let answer=Sys.opaque_identity(ask())in
  ts.(i)<-Int64.sub(Mtime_clock.elapsed_ns())start;
  if checking then (
   if i>0 then (let p,x=edits.(i-1) in
    if lengths then replace gold.(p) (x*n+p);
    gold.(p)<-x*n+p);
   let all=if lengths then order else (let a=Array.copy gold in Array.sort Int.compare a; a) in
   let bound=Array.fold_left(fun b x->if x>all.(rank-1) then min x b else b)max_int cuts in
   let m=ref rank in while !m<n && all.(!m)<bound do incr m done;
   if lengths then Printf.eprintf "%d\n" !m;
   if inspect answer<>Array.sub all 0 !m then failwith(Printf.sprintf "wrong prefix at step %d" i))
 done;
 Array.iter (Printf.printf "%Ld ") ts; print_newline ()

let fresh () =
 let a=Array.copy packed in
 let edit p x=a.(p)<-x*n+p in
 let ask ()=if fraction=100 then (let copy=Array.copy a in Array.stable_sort Int.compare copy;copy)
   else prefix a cuts rank in
 trial edit ask Fun.id

let unpack tree=
 let out=Dynarray.create() in
 let rec walk t=match Option.get(peek t)with
 | T.Binary b->walk b.left;walk b.right
 | T.Element(_,a)->Array.iter(fun(v,s)->Dynarray.add_last out (v*n+Filter.slot s))a
 | _->assert false in
 walk (Option.get tree);Dynarray.to_array out

(* Balanced splits and compact handles from the size sweep. *)
let run peer =
 let sym i=fst raw.(i) in
 let heads=Dynarray.create() in
 Array.iteri(fun i (s,_)->if i=0 || LT.boundary k s then Dynarray.add_last heads i)raw;
 let m=Dynarray.length heads in
 let at i=if i=m then n else Dynarray.get heads i in
 let slots=Array.make n 0 in
 let rec input leaf fork lo hi=
  if hi=lo+1 then (
   let p=at lo in
   let base=Array.sub raw p (at hi-p)in
   Array.fill slots p (Array.length base) lo;
   leaf lo (sym p) {base;updates=[]})
  else (
   let margin=max 1 ((hi-lo)/3) in
   let mid=ref(lo+margin)in
   for i=lo+margin+1 to hi-margin do
    if Symbol.level(sym(at i))>=Symbol.level(sym(at !mid)) then mid:=i
   done;
   let symbol=sym(at !mid)in
   let left=input leaf fork lo !mid in let right=input leaf fork !mid hi in
   fork symbol left right) in
 let limits () =
  let top=max_int,Symbol.nat 1 in
  let low=ref top and high=ref top in
  for i=0 to m-1 do
   let s,x=raw.(at i) in
   if LT.boundary k s then (
    let v=x,s in
    if First.before v !low then (high:= !low;low:=v)
    else if First.before v !high then high:=v)
  done;!low,!high in
 let stop () =
  let a=Array.mapi(fun i (_,x)->x*n+i)raw in
  select a (rank-1) 0 (n-1);
  let pivot=a.(rank-1) and stop=ref max_int in
  for j=0 to m-1 do
   let i=at j in let s,x=raw.(i)in
   if LT.boundary (k+1) s && x*n+i>pivot then stop:=min !stop (x*n+i)
  done;!stop in
 if not peer then (
  let leaves=Array.make m None in
  let leaf i s b=let t=cell(LT.leaf_name s)(T.Element(s,b))in leaves.(i)<-Some t;t in
  let fork symbol left right=cell(LT.binary_name symbol)(T.Binary{symbol;level=Symbol.level symbol;left;right})in
  let tree=input leaf fork 0 m in
  ignore(LT.make_nil());
  let name=Symbol.text "OutTree" in
  let root=match fraction with
   |0->thunk name First.sort (limits(),tree)
   |100->thunk name Full.sort (k,tree)
   |_->thunk name Filter.sort (stop(),tree) in
  let edit p x=
   let i=slots.(p)in let t=Option.get leaves.(i) in
   match Option.get(peek t)with
   | T.Element(s,b)->put t (T.Element(s,{b with updates=(p-at i,x)::b.updates}))
   | _->assert false in
  trial edit (fun()->force root) unpack)
 else (
  let top=max_int,Symbol.nat 1 in
  let lo,hi=if fraction=0 then limits()else top,top in
  let cutoff=if fraction=0 then max_int else if fraction=100 then max_int else stop() in
  let vars=Array.make m None in
  let leaf i _ b=
   let v=I.Var.create b in vars.(i)<-Some(v,ref b);I.Var.watch v in
  let cutoff_run node=
   if Sys.argv.(3)="structural" then
    I.set_cutoff node (I.Cutoff.of_compare Stdlib.compare);
   node in
  let source i s b=let v=leaf i s b in fun bound->
   cutoff_run (I.map v ~f:(fun b->
    if fraction=0 then First.filter_leaf(b,bound)
    else (
     let a=Array.copy b.base in
     Stdlib.List.iter(fun(j,x)->a.(j)<-fst a.(j),x)(Stdlib.List.rev b.updates);
     let kept=Dynarray.create()in
     Array.iter(fun(s,x)->if x*n+Filter.slot s<fst bound then Dynarray.add_last kept(x,s))a;
     let items=Dynarray.to_array kept in
     Array.stable_sort(fun(x,_) (y,_)->Int.compare x y)items;items))) in
  let fork _ left right bound=cutoff_run (I.map2 (left bound) (right bound) ~f:(First.join () ())) in
  let build=input source fork 0 m in
  let take a=
   if Array.length a<rank then None else if fraction=100 || fraction=0 then Some a else (
    let key i=let x,s=a.(i)in x*n+Filter.slot s in
    let pivot=key(rank-1)in
    let stop=Array.fold_left(fun b c->if c>pivot then min b c else b)max_int cuts in
    let len=ref rank in while !len<Array.length a && key !len<stop do incr len done;
    Some(Array.sub a 0 !len))in
  let main=build (if fraction=0 then lo else (cutoff,snd top)) in
  let obs=I.observe(I.map main ~f:take)in
  let backup=lazy(I.observe(I.map (build hi) ~f:take))in
  let edit p x=
   let i=slots.(p)in let v,b=Option.get vars.(i)in
   b:={(!b) with updates=(p-at i,x):: (!b).updates};I.Var.set v !b in
  let ask ()=
   I.stabilize();
   match I.Observer.value_exn obs with
   | Some a->a
   | None->let alt=Lazy.force backup in I.stabilize();Option.get(I.Observer.value_exn alt) in
  trial edit ask (Array.map(fun(x,s)->x*n+Filter.slot s)))
let ()=match Sys.argv.(3)with
 |"fresh"->fresh()|"adapton"->run false|"incremental"|"structural"->run true|s->invalid_arg s
