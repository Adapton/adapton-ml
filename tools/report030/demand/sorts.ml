(* Report 027. Keep sticky separators internal to the sorted stream. *)
open Adapton
module LT=List_tree
module T=struct
include Level_tree
let out_leaf symbol chunk =
 let chunk=(
   let start=if fst chunk.(0)<0 then 1 else 0 in
   (* Published chunks are immutable. Copy only to remove a separator
      or restore an original identity hidden by a moved boundary. *)
   if start=0 && Array.for_all (fun (_,s)->match s.Symbol.kind with Symbol.Call _->false | _->true) chunk
   then chunk else (
   let live=Array.sub chunk start (Array.length chunk-start)in
   Array.iteri(fun i (v,s)-> match s.Symbol.kind with
   | Symbol.Call(original,_)->live.(i)<-v,original
   | _->())live;live))
 in
 cell (Symbol.tag symbol "oelement") (Element (symbol, chunk))
let rec chunk_tree_rec ((c : 'x chunk_list), left, parent) =
  match c with
  | None -> (left, None)
  | Some cl ->
      let level = Symbol.level cl.name in
      if level_lte level parent then begin
        let right_left = out_leaf cl.name cl.chunk in
        (* (the rest forced inside the thunk, as Fumola's force (symbol-`orec1 := thunk { chunkTreeRec(force(cell.next), ..) })) *)
        let right, next = memo (Symbol.tag cl.name "orec1") chunk_tree_rec_rest (cl, right_left, Some level) in
        let left2 = cell (Symbol.tag cl.name "obinary") (Binary { symbol = cl.name; level; left; right }) in
        memo (Symbol.tag cl.name "orec2") chunk_tree_rec (next, left2, parent)
      end
      else (left, c)

(* (the whole cell, as Fumola's closure holds `cell`: its body forces cell.next) *)
and chunk_tree_rec_rest ((cl : 'x chunk_cell), left, parent) = chunk_tree_rec (force cl.next, left, parent)

(** The level tree over a sorted chunk stream up to its first chunk (after the first) whose symbol's level is above
    [l] (Fumola: [chunkStreamTreeUpToLevel]); [None] for the whole stream (Fumola: [chunkStreamTree]). *)
let chunk_stream_tree_up_to ?level (c : 'x chunk_list) : 'x out_chunk tree option =
  match c with
  | None -> None
  | Some c0 ->
      (* (left to right, as Rust and Fumola evaluate: the rest forced, then the first leaf put; OCaml's own order for a
         tuple's parts is right to left) *)
      let rest = force c0.next in
      let leaf = out_leaf c0.name c0.chunk in
      Some (fst (chunk_tree_rec (rest, leaf, level)))

let chunk_stream_tree c = chunk_stream_tree_up_to c

(* Charge only live keys. A sticky separator can occupy slot zero. *)
let live a = Array.length a - (if fst a.(0)<0 then 1 else 0)
(* Store the sizes beside the actual output handles. No budget enters build. *)
type sized={out:int out_chunk tree; count:int; fork:(Symbol.t*sized*sized) option}
let single (cl:int chunk_cell) =
 {out=out_leaf cl.name cl.chunk; count=live cl.chunk; fork=None}
let join tag s a b=
 cell (Symbol.tag s tag) (Binary{symbol=s;level=Symbol.level s;left=a;right=b})
let rec complete (c,left,parent) =
 match c with
 | Some cl when Symbol.level cl.name<=parent ->
  let right,next=memo (Symbol.tag cl.name "orec1") descend (cl,single cl) in
  let node={out=join "obinary" cl.name left.out right.out;
            count=left.count+right.count;fork=Some(cl.name,left,right)} in
  memo (Symbol.tag cl.name "orec2") complete (next,node,parent)
 | _ ->left,c
and descend ((cl:int chunk_cell),leaf) =
 complete(force cl.next,leaf,Symbol.level cl.name)
let rec trim (tree,need) =
 match tree.fork with
 |None->tree.out
 |Some(s,l,r)->
  if need<=l.count then memo (Symbol.tag s "takeL") trim (l,need)
  else join "prefix" s l.out (memo (Symbol.tag s "takeR") trim (r,need-l.count))
(* Walk only the rising gap spine. Each complete right child has no rank argument. *)
(* High gaps carry rank. A low gap's whole right subtree is also low. *)
let rec limited ((c:int chunk_list),left,parent,(need,limit)) =
 match c with
 |Some cl when level_lte (Symbol.level cl.name) parent ->
   let s=cl.name and leaf=single cl in
   let right,next,rest =
    if need<=leaf.count then leaf.out,None,0
    else if Symbol.whole_level s>=limit then
     memo (Symbol.tag s "guide") guide (cl,leaf.out,(need-leaf.count,limit))
    else
     let part,next=memo (Symbol.tag s "orec1") descend (cl,leaf) in
     if need<=part.count then
       memo (Symbol.tag s "takeR") trim (part,need),None,0
     else part.out,next,need-part.count in
   let tree=join "prefix" s left right in
   if rest=0 then tree,None,0
   else memo (Symbol.tag s "spine") limited (next,tree,parent,(rest,limit))
 |_->left,c,need
and guide ((cl:int chunk_cell),leaf,budget)=
 limited(force cl.next,leaf,Some(Symbol.level cl.name),budget)
let limited_prefix (c:int chunk_list) rank limit =
 let cl=Option.get c in
 let first=single cl in
 if rank<=first.count then Some first.out else
 let tree,_,rest=limited(force cl.next,first.out,None,(rank-first.count,limit)) in
 if rest=0 then Some tree else None
end
let n=if Array.length Sys.argv>5 then int_of_string Sys.argv.(5) else 100000
let seed=int_of_string Sys.argv.(1)
let fraction=match Sys.argv.(2) with "first"->0 | s->int_of_string s
let k=if Array.length Sys.argv>6 then int_of_string Sys.argv.(6) else if fraction=0 then 10 else 9
let ()=if n<10000 || n>1000000 || k<8 || k>11 || not (Stdlib.List.mem fraction [0;10;25;50;100]) then invalid_arg "size, K or demand"
let rank=max 1 (n*fraction/100)
type leaf = {base:int LT.chunk; updates:(int * int) list}
(* The list is newest first. A stable ordering preserves that priority
   for repeated writes. Unchanged spans share their original pairs. *)
let iter_leaf b emit =
  let span lo hi =
    for j=lo to hi-1 do emit j b.base.(j) done in
  let rec visit lo = function
    | [] -> span lo (Array.length b.base)
    | (j,_)::tail when j < lo -> visit lo tail
    | (j,x)::tail ->
        span lo j;
        emit j (fst b.base.(j),x);
        visit (j+1) tail in
  match b.updates with
  | [] -> Array.iteri emit b.base
  | updates -> visit 0 (Stdlib.List.stable_sort (fun (i,_) (j,_) -> Int.compare i j) updates)

let moved_head head b =
  LT.boundary k head &&
  match Stdlib.List.assoc_opt 0 b.updates with
  | Some x -> x <> snd b.base.(0)
  | None -> false

(* Select the requested item by median-of-three partitioning. Keys include
   original position, so there are no ties during selection. *)
let rec select a k l h =
 if l<h then (
  let m=(l+h)/2 in
  let x=a.(l) and y=a.(m) and z=a.(h) in
  let p=Int.max (Int.min x y) (Int.min (Int.max x y) z) in
  let i=ref l and j=ref h in
  while !i <= !j do
   while a.(!i)<p do incr i done;
   while a.(!j)>p do decr j done;
   if !i <= !j then (
    let t=a.(!i) in a.(!i)<-a.(!j);a.(!j)<-t;incr i;decr j)
  done;
  if k <= !j then select a k l !j else if k >= !i then select a k !i h)
let prefix a cuts rank =
 let x=Array.copy a in
 select x (rank-1) 0 (Array.length x-1);
 let pivot=x.(rank-1) in
 let stop=Array.fold_left(fun b c->if c>pivot then Int.min b c else b)max_int cuts in
 let m=ref rank in
 for j=rank to Array.length x-1 do
  if x.(j)<stop then (x.(!m)<-x.(j);incr m)
 done;
 let ans=Array.sub x 0 !m in
 Array.stable_sort Int.compare ans;ans
module First=struct
(* Use (key, original slot) to preserve stable ties across independent leaves. *)
let slot s=match s.Symbol.kind with Symbol.Nat i->i | _->assert false
let before (v,s) (w,t)=v<w || (v=w && slot s<slot t)
let filter_leaf (b,(w,t)) =
 let kept=Dynarray.create() in
 iter_leaf b (fun _ (s,v)->if v<w || (v=w && slot s<slot t)then Dynarray.add_last kept (v,s));
 let v=Dynarray.to_array kept in
 Array.stable_sort(fun (x,_) (y,_)->Int.compare x y)v;v
let leaf (_,limit) s b=memo(Symbol.tag s "leafSort")filter_leaf(b,limit)
let join _ _ a b =
 let m=Array.length a and n=Array.length b in
 if m=0 then b else if n=0 then a else (
  let i=ref 0 and j=ref 0 in
  Array.init (m+n)(fun _->
   if !j=n || (!i<m && before a.(!i) b.(!j)) then
    (incr i;a.(!i-1)) else (incr j;b.(!j-1))))
let sort ((lo,hi),t) =
 let pass name bound=within_space (Symbol.text name)(fun()->
  LT.reduce_env (get t) (lo,bound) [||] leaf join)in
 let a=pass "primary" lo in
 let a=if Array.length a=0 then pass "fallback" hi else a in
 let s=if Array.length a=0 then snd lo else snd a.(0)in
 Some(cell (Symbol.tag s "oelement") (T.Element(s,a)))
end
module Filter=struct
let slot s=match s.Symbol.kind with Symbol.Nat i->i-1 | _->assert false
let key x=if x<0 then lnot x else x
let le x y=key x<=key y
let materialize (head,b,nil,stop) =
 let moved=moved_head head b in
 let kept=Dynarray.create() in
 let start=slot head in
 if moved && snd b.base.(0)*n+start<stop then
   Dynarray.add_last kept (head,lnot(snd b.base.(0)));
 iter_leaf b (fun j ((_s,x) as item)->
   if x*n+start+j<stop then
    if moved && j=0 then (
     let rec below i=let u=Symbol.call head (Symbol.nat i)in
      if LT.boundary k u then below(i+1)else u in
     Dynarray.add_last kept (below 1,x))
    else Dynarray.add_last kept item);
 if Dynarray.length kept=0 then None else T.leaf_sort(head,Dynarray.to_array kept,nil,le)
let sort_leaf stop head b =
 memo (Symbol.call (Symbol.text "chunkSort") head) materialize (head,b,thunk_at LT.nil_name,stop)
let join _ symbol l r=LT.sort_binary (k,le) symbol l r

let sort (stop,t) =
 let ask name bound=within_space (Symbol.text name)(fun()->
  let stream=LT.reduce_env (get t) bound None sort_leaf join in
  match stream with None->None | Some _->T.limited_prefix stream rank (k+1)) in
 match ask "filtered" stop with
 |Some _ as answer->answer
 |None->ask "fallback" max_int
end
module Full=struct
let materialize (head,b,nil,le) =
 if b.updates=[] then T.leaf_sort (head,b.base,nil,le)
 else (
   (* Write directly into the array the stable sort already needs. *)
   let offset=if moved_head head b then 1 else 0 in
   let len=Array.length b.base + offset in
   let keyed=Array.make len (lnot (snd b.base.(0)),head) in
   let rec below i=let u=Symbol.call head (Symbol.nat i) in
     if LT.boundary k u then below (i+1) else u in
   let first=if offset=1 then below 1 else fst b.base.(0) in
   iter_leaf b (fun j (s,x) ->
     let name=if j=0 then first else s in
     keyed.(j+offset)<-(x,name));
   Counters.add "chunkElements" len;
   Counters.inc "chunks";
   T.sort_by_le le keyed;
   Some T.{chunk=keyed;name=head;next=nil})
let sort_leaf (_,le) head b =
 memo (Symbol.call (Symbol.text "chunkSort") head) materialize (head,b,thunk_at LT.nil_name,le)
let key x=if x<0 then lnot x else x
let le=fun x y->key x<=key y
let sort (k,t) = within_space (Symbol.text "outputTree")(fun()->
 T.chunk_stream_tree (LT.reduce_env (get t) (k,le) None sort_leaf LT.sort_binary))
end
