(* Fixed positions, movable reads. A blank is neither a use nor a binder.
   The environment is private. The reader observes every resolved use. *)
open Adapton
let testing = args.(1)="check"
let n,k,seed,width = int_of_string args.(2),int_of_string args.(3),
                     int_of_string args.(4),int_of_string args.(6)
let scenario = args.(7)
let rng = Stdlib.Random.State.make [|seed|]
let rand n = Stdlib.Random.State.int rng n
let blank = (-1,3)
let program = Array.init n (fun i ->
  if i<width then i,1 else
  let key = rand width in key,(if rand 8=0 then 1+rand 2 else 0))
let starts = Array.of_list (Stdlib.List.filter (fun i ->
  i=0 || Symbol.whole_level (Symbol.text ("L"^string_of_int(i+1)))>=k)
  (Stdlib.List.init n Fun.id))
let m = Array.length starts
let owner = Array.make n 0
let stop j = if j+1=m then n else starts.(j+1)
let () = Array.iteri (fun j a -> Array.fill owner a (stop j-a) j) starts

(* Every eight operations restore the source. Insert and remove a
   non-final read, then move the last read in both directions. *)
let edits =
  let rows = Dynarray.create () in
  let push xs = Dynarray.add_last rows xs in
  let used = Array.make n false in
  let rec reserve lo hi =
    let p = lo+rand (hi-lo) in
    if used.(p) then reserve lo hi else (used.(p)<-true;p) in
  for j=0 to 15 do
    let a = reserve width (n/2) in
    let name = width+j in
    let base = rand width,1+rand 2 in
    let binding = name,snd base and use = name,0 in
    if j mod 4=0 then program.(reserve (a+1) (a+128))<-use;
    let p = reserve (a+1) (a+128) in
    let q = reserve (a+128) (a+512) in
    let r = if scenario="near" then reserve (a+512) (a+2048)
            else reserve (a+n/3) n in
    program.(a) <- (if scenario="uses" then binding else base);
    program.(p)<-blank; program.(q)<-blank; program.(r)<-blank;
    if scenario="uses" then push [q,use] else push [a,binding];
    push [r,use];
    push [p,use];
    push [p,blank];
    if scenario="uses" then (
      push [r,blank;p,use];
      push [p,blank;r,use])
    else (
      push [r,blank;q,use];
      push [q,blank;r,use]);
    push [r,blank];
    if scenario="uses" then push [q,blank] else push [a,base]
  done;
  Dynarray.to_array rows
let chunks = Array.mapi (fun j a -> Array.sub program a (stop j-a)) starts
let initial = Array.make width 0
let visits = ref 0 and slots = ref 0

(* Both libraries receive the same immutable inputs. The limit is one
   past the largest extension ID that might be read after this chunk. *)
let check prev (a,body,limit) =
  if testing then (incr visits;slots:= !slots+Array.length body);
  let env = ref (Array.copy prev) in
  let out = Array.mapi (fun j (key,op) ->
    if op=3 then 0
    else if op=0 then (if key<Array.length !env then !env.(key) else 0)
    else (
      if key>=Array.length !env then (
        let bigger = Array.make (key+1) 0 in
        Array.blit !env 0 bigger 0 (Array.length !env); env:=bigger);
      !env.(key)<-(if op=1 then a+j+1 else -(a+j+1));
      0)) body in
  (if Array.length !env<=limit then !env else Array.sub !env 0 limit),out

module Positions = Set.Make(Int)
let maximum set = Option.value ~default:(-1) (Positions.max_elt_opt set)
let extension (key,op) = op=0 && key>=width
let editor strategy =
  let body = Array.copy chunks in
  let limits = Array.make m (if strategy="plain" then max_int else width) in
  let uses = Hashtbl.create 16 and live = Array.make m Positions.empty in
  let positions key = Option.value ~default:Positions.empty (Hashtbl.find_opt uses key) in
  let dirty = ref [] and pending = Array.make m false in
  let mark j = if not pending.(j) then (pending.(j)<-true;dirty:=j:: !dirty) in
  let boundary set = match Positions.max_elt_opt set with
    | None -> 0 | Some p -> owner.(p) in
  (* Retain a conservative limit until a binding edit. Never delay growth.
     Recheck each queued boundary once, even if several moves cancel. *)
  let deferred = strategy="lazy" in
  let queued = Array.make m false and stale = ref [] in
  let required j = max width (1+maximum live.(j)) in
  let publish_limit j limit =
    if limits.(j)<>limit then (limits.(j)<-limit;mark j) in
  let flush () =
    Stdlib.List.iter (fun j ->
      queued.(j)<-false;
      publish_limit j (required j)) !stale;
    stale:=[] in
  let adjust key f =
    let old = positions key in
    let next = f old in
    if Positions.is_empty next then Hashtbl.remove uses key
    else Hashtbl.replace uses key next;
    let lo = boundary old and hi = boundary next in
    for j=min lo hi to max lo hi-1 do
      live.(j) <- (if lo<hi then Positions.add else Positions.remove) key live.(j);
      let limit = required j in
      if deferred && limit<limits.(j) then (
        if not queued.(j) then (queued.(j)<-true;stale:=j:: !stale))
      else publish_limit j limit
    done in
  let rebuild () =
    let high = ref width in
    for j=m-1 downto 0 do
      if limits.(j)<> !high then (limits.(j)<- !high;mark j);
      Array.iter (fun ((key,_) as v) -> if extension v then high:=max !high (key+1)) body.(j)
    done in
  let clear () = Stdlib.List.iter (fun j -> pending.(j)<-false) !dirty; dirty:=[] in
  let indexed = strategy="index" || deferred in
  if indexed then Array.iteri (fun p ((key,_) as v) ->
    if extension v then adjust key (Positions.add p)) program
  else if strategy="rebuild" then rebuild ();
  clear ();
  let input j = starts.(j),body.(j),limits.(j) in
  let update send changes =
    (* Apply the complete edit before exposing either end of a move. *)
    let affected = ref [] and binding_changed = ref false in
    let binder (_,op) = op=1 || op=2 in
    Stdlib.List.iter (fun (p,v) ->
      let j=owner.(p) in
      let offset=p-starts.(j) in
      if not pending.(j) then (body.(j)<-Array.copy body.(j);mark j);
      let old = body.(j).(offset) in
      if deferred && (binder old || binder v) then binding_changed:=true;
      if indexed then (
        let change key f =
          let previous = Option.value ~default:(positions key) (Stdlib.List.assoc_opt key !affected) in
          affected := (key,f previous)::Stdlib.List.remove_assoc key !affected in
        if extension old then change (fst old) (Positions.remove p);
        if extension v then change (fst v) (Positions.add p));
      body.(j).(offset)<-v) changes;
    if indexed then Stdlib.List.iter (fun (key,set) -> adjust key (fun _ -> set)) !affected
    else if strategy="rebuild" then rebuild ();
    if !binding_changed then flush ();
    Stdlib.List.iter (fun j -> send j (input j)) !dirty;
    clear () in
  let validate gold =
    let high=ref width and last=Hashtbl.create 16 in
    for i=n-1 downto 0 do
      let j=owner.(i) and key,op=gold.(i) in
      if i=stop j-1 && strategy<>"plain" then (
        if indexed then assert (required j= !high);
        if deferred && queued.(j) then assert (limits.(j)>= !high)
        else assert (limits.(j)= !high));
      if op=0 && key>=width then (
        high:=max !high (key+1);
        if not (Hashtbl.mem last key) then Hashtbl.add last key i)
    done;
    if indexed then (
      assert (Hashtbl.length last=Hashtbl.length uses);
      Hashtbl.iter (fun key i -> assert (maximum (positions key)=i)) last) in
  input,update,validate
(* A parent orders the visits, but never reads a child's answer array.
   The editor reads those arrays from the individual settled thunks.
   The view is current only after the outer force. *)
let projected input =
  let id j field = Symbol.nat (1 + 4*j + field) in
  let src = Array.init m (fun j -> cell (id j 0) (input j)) in
  let env = Array.init (m+1) (fun j -> cell_at (id j 2)) in
  let handles = Array.make m None in
  put env.(0) initial;
  let done_field = [Proj.field 0] in
  let demand t : unit = force_at t done_field in
  let visit (left,j,right) =
    Option.iter demand left;
    let value,result = check (get env.(j)) (get src.(j)) in
    put env.(j+1) value;
    Option.iter demand right;
    (),result in
  let rec build lo hi =
    if lo=hi then None else
    let j = (lo+hi)/2 in
    let l = build lo j in
    let r = build (j+1) hi in
    let t = thunk (id j 3) visit (l,j,r) in
    handles.(j) <- Some t;
    Some t in
  let root = Option.get (build 0 m) in
  let edit j x = poke src.(j) x in
  let ask () = demand root in
  let inspect () = Array.map (fun t -> snd (Option.get (peek_thunk (Option.get t)))) handles in
  edit,ask,inspect
module I = Incremental.Make ()
type tree = Leaf of int array | Pair of tree * tree
let peer input =
  I.State.set_max_height_allowed I.State.t 8192;
  let inputs = Array.init m (fun j -> I.Var.create (input j)) in
  let env = ref (I.const initial) in
  let leaves = Array.map (fun src ->
    let checked = I.map2 !env (I.Var.watch src) ~f:check in
    let next = I.map checked ~f:fst in
    I.set_cutoff next (I.Cutoff.of_compare Stdlib.compare);
    env := next;
    I.map checked ~f:(fun (_,r) -> Leaf r)) inputs in
  let rec join a b =
    if b-a=1 then leaves.(a) else
    let mid=(a+b)/2 in
    I.map2 (join a mid) (join mid b) ~f:(fun l r -> Pair(l,r)) in
  let root=I.observe (join 0 m) in
  let edit j x = I.Var.set inputs.(j) x in
  let ask ()=I.stabilize (); ignore(I.Observer.value_exn root) in
  let inspect ()=
    let rec flatten t acc=match t with
      | Leaf r -> r::acc
      | Pair(l,r) -> flatten l (flatten r acc) in
    Array.of_list (flatten (I.Observer.value_exn root) []) in
  edit,ask,inspect

let verify gold outputs =
  let last = Hashtbl.create width in
  Array.iteri (fun i (key,op) ->
    let expected = match op with
      | 3 -> 0
      | 0 -> (match Hashtbl.find_opt last key with
        | None -> 0
        | Some p -> if snd gold.(p)=1 then p+1 else -(p+1))
      | _ -> Hashtbl.replace last key i; 0 in
    let j=owner.(i) in
    assert (outputs.(j).(i-starts.(j))=expected)) gold

let () =
  let on=ref false in assert (on:=true;true);
  if not !on then failwith "checks disabled";
  set_mode Timing;
  let gold=if testing then Array.copy program else [||] in
  let times=Array.make 129 0. in
  let work=Array.make 129 (0,0) in
  let system,strategy = match String.split_on_char '-' args.(5) with
    | [s;t] -> s,t | _ -> assert false in
  assert (Stdlib.List.mem strategy ["index";"rebuild";"plain";"lazy"]);
  Gc.full_major ();
  let start=now () in
  let input,update,validate = editor strategy in
  let send,ask,inspect = match system with
    | "adapton" -> projected input | "peer" -> peer input | _ -> assert false in
  for i=0 to 128 do
    if i>0 then update send edits.(i-1);
    ask ();
    times.(i)<-1e6 *. (now () -. start);
    if testing then (
      if i>0 then Stdlib.List.iter (fun (p,v) -> gold.(p)<-v) edits.(i-1);
      validate gold;
      verify gold (inspect ());
      if i mod 8=0 then assert (gold=program);
      work.(i)<- !visits,!slots;
      visits:=0;slots:=0)
  done;
  if testing then (
    let b=Buffer.create 400000 in
    let emit (key,op) = Printf.bprintf b "%d,%d;" key op in
    Array.iter emit program;
    Array.iter (Printf.bprintf b "%d,") starts;
    Array.iter (fun xs -> Buffer.add_char b '/';Stdlib.List.iter (fun (i,v) ->
      Printf.bprintf b "%d:" i;emit v) xs) edits;
    Buffer.add_char b '|';
    Array.iter (fun (v,s) -> Printf.bprintf b "%d,%d;" v s) work;
    publish (Buffer.contents b))
  else publish (String.concat " " (Array.to_list (Array.map (Printf.sprintf "%.0f") times)))
