(* Paired one- and eight-spelling workloads. Every slot and edit has a stable index. *)
open Adapton
let arg i=int_of_string Sys.argv.(i)
let mode,n,k,seed,client,width=Sys.argv.(1),arg 2,arg 3,arg 4,Sys.argv.(5),arg 6
let rng=Stdlib.Random.State.make [|seed|]
let rand n=Stdlib.Random.State.int rng n
let keys=Array.init width(fun i->Symbol.text("x"^string_of_int i))
(* 0 use, 1 int binder, 2 bool binder. Draw a spelling even for the control. *)
let program=Array.init n(fun i->
 if i<8 then i mod width,1 else
 let key=rand 8 mod width in
 key,(if rand 8=0 then 1+rand 2 else 0))
let sym i=Symbol.text ("L"^string_of_int(i+1))
let starts=Array.of_list(Stdlib.List.filter(fun i->i=0||Symbol.whole_level(sym i)>=k)(Stdlib.List.init n Fun.id))
let m=Array.length starts
let owner=Array.make n 0
let chunks=Array.mapi(fun j a->
 let b=if j+1=m then n else starts.(j+1)in
 Array.fill owner a (b-a) j; a,Array.sub program a (b-a))starts
let candidates=Array.of_list(Stdlib.List.filter(fun i->i>=8&&snd program.(i)<>0)(Stdlib.List.init n Fun.id))
let edits=Array.init 64(fun _->candidates.(rand(Array.length candidates)))
let check read (a,body,omit)=
 let local=Array.make width 0 and changed=ref 0 in
 let result=Array.mapi(fun j (key,op)->
  let i=a+j in
  if i=omit then 0
  else if op=0 then (
    if local.(key)=0 then local.(key)<-read key;
    local.(key))
  else (changed:= !changed lor (1 lsl key);
        local.(key)<-(if op=1 then i+1 else -(i+1));0))body in
 !changed,local,result
let name s a=Symbol.text(s^string_of_int(a+1))
let step read publish before _ (src,dst)=
 let ((a,_,_)as input)=get src in
 let env=get before in
 let mask,values,result=check (read env) input in
 put dst result;
 if mask=0 then env else publish a env mask values
let has mask i=mask land (1 lsl i)<>0
let direct a env mask values=
 Array.mapi(fun i old->if has mask i then
   cell(Symbol.call(name "export" a) keys.(i))values.(i) else old)env
(* D1 batch. Write each changed leaf and its parent once. *)
let general a env mask values=
 let open Hash_trie in
 let name=name "context" a in
 let leaf bit old=
  let edits=ref [] in
  Array.iteri(fun i key->if has mask i && Hash_trie.bit key 0=bit
    then edits:=(key,values.(i)):: !edits)keys;
  if !edits=[] then old,0 else
  match get old with
  | Leaf(n,xs)->
    let ys=Stdlib.List.fold_left(fun acc (key,v)->update key (Set v) acc)xs !edits in
    let m=Stdlib.List.length ys in
    cell(node_name name (if bit=0 then "/0" else "/1")) (Leaf(m,ys)),m-n
  | _->assert false in
 match get env.root with
 | Branch(n,l,r)->
   let l,dl=leaf 0 l in let r,dr=leaf 1 r in
   {name;depth=1;root=cell(node_name name "/")(Branch(n+dl+dr,l,r))}
 | _->assert false
let lookup env i=Option.get(Hash_trie.find env keys.(i))
let read env i=get env.(i)
let incremental init f=
 let items=Array.map(fun(a,b)->sym a,(cell(name "src" a)(a,b,-1),cell_at(name "out" a)))chunks in
 let lp=Loop.make ~name:(Symbol.text "scope") items ~init f in
 let edit j x=let a,b=chunks.(j) in poke (fst(snd items.(j))) (a,b,x) in
 let ask ()=ignore(force(Option.get lp.root)) in
 let inspect ()=Array.map(fun(_,(_,dst))->Option.get(peek dst))items in
 edit,ask,inspect
let fresh ()=
 let omit=ref (-1) and out=Array.make m [||] in
 let ask ()=let env=Array.make width 0 in Array.iteri(fun j(a,b)->
   let mask,u,r=check (Array.get env) (a,b,!omit) in
   Array.iteri(fun key value->if has mask key then env.(key)<-value)u;
   out.(j)<-r)chunks in
 (fun _ x->omit:=x),ask,(fun()->out)
(* Independent oracle, retaining the last source index of each spelling. *)
let verify omit outputs=
 let last=Array.make width (-1) in
 Array.iteri(fun i (key,op)->
  let expected=if i=omit then 0 else if op<>0 then(last.(key)<-i;0)
   else let p=last.(key) in if snd program.(p)=1 then p+1 else -(p+1) in
  let j=owner.(i) in assert(outputs.(j).(i-starts.(j))=expected))program
(* Optional edit selection only. Prefer binders reaching the most uses in later chunks. *)
let () =
  if Sys.getenv_opt "SCOPE_EDITS" = Some "reach" then (
    let last=Array.make width (-1) and count=Array.make n 0 in
    Array.iteri (fun i (key,op) ->
      if op<>0 then last.(key)<-i
      else let p=last.(key) in
        if owner.(i)<>owner.(p) then count.(p)<-count.(p)+1) program;
    let ranked=Array.copy candidates in
    Array.stable_sort (fun a b -> compare count.(b) count.(a)) ranked;
    Array.blit ranked 0 edits 0 (Array.length edits))
(* Adapter for Report 026. Share its checker, source chunks and verification. *)
module I = Incremental.Make ()
type tree = Leaf of int array | Pair of tree * tree
let peer () =
  I.State.set_max_height_allowed I.State.t 8192;
  let inputs = Array.map (fun (a,b) -> I.Var.create (a,b,-1)) chunks in
  let env = Array.init width (fun _ -> I.const 0) in
  let leaves = Array.map (fun src ->
    let before = I.all (Array.to_list env) in
    let checked = I.map2 before (I.Var.watch src) ~f:(fun old input ->
      check (Array.get (Array.of_list old)) input) in
    Array.iteri (fun i prev ->
      env.(i) <- I.map2 prev checked ~f:(fun v (mask,u,_) ->
        if has mask i then u.(i) else v)) env;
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
 set_mode(Timing);
 Gc.full_major();
 let times=Array.make 129 0. in
 let t=Sys.time() in
 let edit,ask,inspect=match client with
 | "peer"->peer()
 | "fresh"->fresh()
 | "general"->incremental (Hash_trie.empty ~name:(name "context" (-1)) ~depth:1) (step lookup general)
 | "bespoke"->incremental (Array.map(fun key->cell(Symbol.call(name "export" (-1))key)0)keys) (step read direct)
 | _->assert false in
 Array.iteri(fun i _->
  let line=edits.(max 0 (i-1)/2) in let omit=if i mod 2=1 then line else -1 in
  if i>0 then edit owner.(line) omit;
  ask();times.(i)<-1e6*.(Sys.time()-.t);
  if mode="check" then verify omit (inspect());
 )times;
 if mode="time" then (Array.iter(Printf.printf "%.0f ")times;print_newline())
