open Adapton
module I = Incremental.Make ()
let int i=int_of_string args.(i)
let mode,client=args.(1),args.(2)
let n,k,seed,steps=int 3,int 4,int 5,int 6
let stride=int 11
let initial=int 7=1 and reverse=int 8=1 and yfirst=int 9=1 and lag=int 10
let input=Array.init n (fun i -> if n=2 then 1 else 1+((i*37+seed*17+i/97) mod 8))
let sum lo hi =
  let x=ref 0 in
  for i=lo to hi-1 do x:= !x+input.(i) done;
  !x
let solve flag a b=if flag then a+b,b else a,a+b
let fresh cached =
  let flag=ref initial in
  let calc ()=sum 0 (n/2),sum (n/2) n in
  let fixed=if cached then calc () else 0,0 in
  (fun v->flag:=v),(fun () -> let a,b=if cached then fixed else calc () in solve !flag a b)

let sizes=ref []
let partition leaf join =
  let starts=ref [] in
  for i=(n-1)/stride downto 1 do
    let x=i*stride in
    if x<>n/2 && Symbol.whole_level (Symbol.nat i)>=k then starts:=x:: !starts
  done;
  let half lo hi =
    let cuts=Array.of_list (lo::Stdlib.List.filter (fun i -> lo<i && i<hi) !starts @ [hi]) in
    let rec build i j =
      if i+1=j then (
        if mode="count" then sizes:=(cuts.(j)-cuts.(i)):: !sizes;
        leaf cuts.(i) cuts.(j))
      else let mid=(i+j)/2 in
        let l=build i mid in let r=build mid j in join l r
    in build 0 (Array.length cuts-1) in
  let l=half 0 (n/2) in let r=half (n/2) n in l,r

let setup x y =
  if reverse then (let b=y () in let a=x () in a,b)
  else (let a=x () in let b=y () in a,b)

let adapton () =
  let flag=cell (Symbol.text "mode") initial in
  let counter=ref 0 in
  let name ()=incr counter; Symbol.nat !counter in
  let leaf i j=thunk (name ()) (fun () -> sum i j) () in
  let join a b=thunk (name ()) (fun () -> let x=force a in x+force b) () in
  let l,r=partition leaf join in
  let xn=Symbol.text "X" and yn=Symbol.text "Y" in
  let x ()=thunk xn (fun () ->
    let m=get flag in let a=force l in
    if m then a+force (thunk_at yn) else a) () in
  let y ()=thunk yn (fun () ->
    let m=get flag in let b=force r in
    if m then b else b+force (thunk_at xn)) () in
  let a,b=setup x y in
  let root=thunk (Symbol.text "pair") (fun () ->
    if yfirst then (let v=force b in force a,v)
    else (let u=force a in u,force b)) () in
  put flag,(fun () -> force root)

let incremental () =
  let var=I.Var.create initial in
  let flag=I.Var.watch var in
  let graph ()=partition (fun i j->I.const (sum i j)) (fun a b -> I.map2 a b ~f:(+)) in
  let pair a b=I.map2 a b ~f:(fun x y->x,y) in
  let point m (l,r) = if m then pair (I.map2 l r ~f:(+)) r else pair l (I.map2 l r ~f:(+)) in
  let observe t =
    let obs=I.observe t in fun () -> I.stabilize (); I.Observer.value_exn obs in
  let ask=match client with
  | "dual" ->
    let l,r=graph () in
    let a=ref l and b=ref r in
    let guard i=if lag=i then I.map flag ~f:Fun.id else flag in
    let x ()=I.bind (guard 1) ~f:(fun m -> if m then I.map2 l !b ~f:(+) else l) in
    let y ()=I.bind (guard 2) ~f:(fun m -> if m then r else I.map2 !a r ~f:(+)) in
    let u,v=setup x y in
    a:=u; b:=v;
    let ox,oy=if yfirst then (let q=I.observe v in I.observe u,q)
      else (let p=I.observe u in p,I.observe v) in
    (fun () -> I.stabilize (); I.Observer.value_exn ox,I.Observer.value_exn oy)
  | "one" ->
    let l,r=graph () in
    observe (I.map2 flag (pair l r) ~f:(fun m (a,b) -> solve m a b))
  | "prebuilt" ->
    let g=graph () in
    observe (I.if_ flag ~then_:(point true g) ~else_:(point false g))
  | "rebuild" -> observe (I.bind flag ~f:(fun m->point m (graph ())))
  | _ -> invalid_arg client in
  I.Var.set var,ask

let create ()=match client with
  | "fresh" -> fresh false | "cached" -> fresh true
  | "adapton" -> adapton () | _ -> incremental ()
let active i=if i mod 2=0 then initial else not initial
let run () =
  set_mode (if mode="history" || mode="fixture" then History else if mode="count" then Performance else Timing);
  reset_stats ();
  let t=Array.make (steps+1) 0. in
  let index=ref 0 and mismatch=ref None in
  let inc ()=I.State.num_nodes_created I.State.t,I.State.num_nodes_recomputed I.State.t in
  let before=ref (0,0) and warm=ref (stats ()) in
  let total=if mode="time" then 0 else Array.fold_left (+) 0 input in
  let gold=if mode="time" then 0,0 else sum 0 (n/2),sum (n/2) n in
  Gc.full_major ();
  try
    let start=now () in
    let edit,demand=create () in
    for i=0 to steps do
      index:=i;
      if i>0 then edit (active i);
      let x,y=demand () in
      t.(i)<-now ()-.start;
      if mode<>"time" then (
        if i=0 then (before:=inc (); warm:=stats ());
        let a,b=gold in
        if (x,y)<>(if active i then (total,b) else (a,total))
        then (if !mismatch=None then mismatch:=Some(i,x,y)))
    done;
    match !mismatch with
    | Some(i,x,y) -> Printf.sprintf "wrong %d %d %d" i x y
    | None when mode="time" -> String.concat "," (Array.to_list (Array.map (fun x->Printf.sprintf "%.3f" (x*.1e6)) t))
    | None when mode="fixture" -> History.to_json (history ())
    | None when mode="history" ->
       let h=history () in Printf.sprintf "ok %d %d" (Stdlib.List.length h.events) (Stdlib.List.length h.edges)
    | None ->
       let made,recomputed=inc () and m,r= !before and s=stats () in
       Printf.sprintf "ok %d %d %d %d %d %d %d %d" m (made-m) r (recomputed-r)
         (s.edge_signals- !warm.edge_signals) (s.repair_checks- !warm.repair_checks)
         (s.reevaluations- !warm.reevaluations) (Stdlib.List.length !sizes)
  with exn ->
    match !mismatch with
    | Some(i,x,y) -> Printf.sprintf "wrong %d %d %d" i x y
    | None -> Printf.sprintf "exception %d %s" !index (Printexc.to_string exn)
let ()=publish (run ())
