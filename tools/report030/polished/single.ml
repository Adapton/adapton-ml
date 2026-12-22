(* One spelling, many binders. Source and result arrays share local-symbol cuts. *)
open Adapton
let mode=Sys.argv.(1)
let arg i=int_of_string Sys.argv.(i)
let n,k,seed=arg 2,arg 3,arg 4
let movie=mode="history"
let rng=Stdlib.Random.State.make [|seed|]
let rand n=Stdlib.Random.State.int rng n
(* 0 = use x + 1, 1 = bind Int, 2 = bind Bool. *)
let program=if movie then [|1;0;1;0;0;2;0;1;0|] else
 Array.init n (fun i->if i=0 then 1 else if rand 8=0 then 1+rand 2 else 0)
let sym i=Symbol.text ("L"^string_of_int(i+1))
let starts=Array.of_list(Stdlib.List.filter(fun i->i=0||Symbol.whole_level(sym i)>=k)(Stdlib.List.init n Fun.id))
let m=Array.length starts
let owner=Array.make n 0
let chunks=Array.mapi(fun j a->
 let b=if j+1=m then n else starts.(j+1)in
 Array.fill owner a (b-a) j; a,Array.sub program a (b-a))starts
let candidates=Array.of_list(Stdlib.List.filter(fun i->i>0&&program.(i)<>0)(Stdlib.List.init n Fun.id))
let edits=if movie then [|2|] else Array.init 64(fun _->candidates.(rand(Array.length candidates)))
let check read (a,body,omit)=
 let env=ref 0 in
 let bound=ref false in
 let result=Array.mapi(fun j op->
  let i=a+j in
  if i=omit then 0
  else if op=0 then (if !env=0 then env:=read(); !env)
  else (bound:=true;env:=(if op=1 then i+1 else -(i+1));0))body in
 !bound,!env,result
let name s a=Symbol.text(s^string_of_int(a+1))
let key=Symbol.text "x"
let step read publish before _ (src,dst)=
 let ((a,_,_)as input)=get src in
 let env=get before in
 let bound,value,result=check (fun()->read env) input in
 put dst result;
 if bound then publish a env value else env
let direct a _ value=cell(name "export" a)value
let general a env value=Hash_trie.add env ~name:(name "context" a) key value
let lookup env=Option.get(Hash_trie.find env key)
let incremental init f=
 let items=Array.map(fun(a,b)->sym a,(cell(name "src" a)(a,b,-1),cell_at(name "out" a)))chunks in
 let lp=Loop.make ~name:(Symbol.text "scope") items ~init f in
 let edit j x=let a,b=chunks.(j) in poke (fst(snd items.(j))) (a,b,x) in
 let ask ()=ignore(force(Option.get lp.root)) in
 let inspect ()=Array.map(fun(_,(_,dst))->Option.get(peek dst))items in
 edit,ask,inspect
let fresh ()=
 let omit=ref (-1) and out=Array.make m [||] in
 let ask ()=let env=ref 0 in Array.iteri(fun j(a,b)->
   let bound,u,r=check (fun()-> !env) (a,b,!omit) in if bound then env:=u;out.(j)<-r)chunks in
 (fun _ x->omit:=x),ask,(fun()->out)
(* Adapter for Report 026. Share its checker, source chunks and verification. *)
module I = Incremental.Make ()
type tree = Leaf of int array | Pair of tree * tree
let peer () =
  I.State.set_max_height_allowed I.State.t 8192;
  let inputs = Array.map (fun (a,b) -> I.Var.create (a,b,-1)) chunks in
  let env = ref (I.const 0) in
  let leaves = Array.map (fun src ->
    let checked = I.map2 !env (I.Var.watch src) ~f:(fun old input ->
      check (fun () -> old) input) in
    env := I.map2 !env checked ~f:(fun old (bound,v,_) -> if bound then v else old);
    I.map checked ~f:(fun (_,_,r) -> Leaf r)) inputs in
  let rec join a b =
    if b-a=1 then leaves.(a) else
    let mid=(a+b)/2 in
    I.map2 (join a mid) (join mid b) ~f:(fun l r -> Pair(l,r)) in
  let root=I.observe (join 0 m) in
  let edit j x=let a,b=chunks.(j) in I.Var.set inputs.(j) (a,b,x) in
  let ask ()=I.stabilize (); ignore(I.Observer.value_exn root) in
  let inspect ()=
    let rec flatten t acc=match t with
      | Leaf r -> r::acc
      | Pair(l,r) -> flatten l (flatten r acc) in
    Array.of_list (flatten (I.Observer.value_exn root) []) in
  edit,ask,inspect

let ()=
 assert (Stdlib.List.mem Sys.argv.(5) ["general";"bespoke";"fresh";"peer"]);
 assert (Stdlib.List.mem mode ["check";"time"]);
 set_mode(if movie then History else Timing);
 Gc.full_major();
 let t=Sys.time() in
 let edit,ask,inspect=if Sys.argv.(5)="peer" then peer() else if Sys.argv.(5)="fresh" then fresh()else
  if Sys.argv.(5)="general" then incremental (Hash_trie.empty ~name:(name "context" (-1)) ~depth:1) (step lookup general)
  else incremental (cell(name "export" (-1)) 0) (step get direct) in
 let times=Array.make(2*Array.length edits+1)0. in
 Array.iteri(fun i _->
  let line=edits.(max 0 (i-1)/2) in let omit=if i mod 2=1 then line else -1 in
  if i>0 then edit owner.(line) omit;
  ask();times.(i)<-1e6*.(Sys.time()-.t);
  if movie||mode="check" then (
    assert(!e.stack=[]);
    let result=Array.concat(Array.to_list(inspect())) in
    Array.iteri(fun j x->
      let rec find p=if p=omit||program.(p)=0 then find(p-1)
        else if program.(p)=1 then p+1 else -(p+1) in
      assert(x=(if program.(j)=0 then find(j-1)else 0)))result;
    if movie then (Printf.eprintf "%d " (Stdlib.List.length(history()).events);
      Array.iter(Printf.eprintf "%d ")result;Printf.eprintf "\n"));
 )times;
 if movie then print_string(History.to_json(history()))
 else if mode<>"counts" then (Array.iter(Printf.printf "%.0f ")times;print_newline())
