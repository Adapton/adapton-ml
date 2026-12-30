(* A region has a fixed set of exports. Static heights avoid dynamic cycle
   checks. The ordinary thunk owns the ordered trace of boundary reads. *)
type boundary = Export | Local | Listening

type region = {
  mutable history_id : int;
  engine : Engine.engine;
  clock : int Engine.cell;
  mutable boundary : boundary;
  mutable epoch : int;
  mutable sealed : bool;
  mutable running : bool;
  mutable broken : bool;
  mutable buckets : job list array;
  mutable buffer : job array;
  mutable used : int;
  mutable dense : bool;
  mutable high : int;
  mutable ready : int array;
  mutable sources : job list;
  mutable count : int;
}
and job = {
  region : region;
  rank : int;
  children : job list;
  mutable parents : job list;
  mutable active : bool;
  mutable selected : bool;
  mutable dirty : bool;
  mutable queued : bool;
  mutable run : unit -> bool;
}

type 'a t = { job : job; mutable cached : 'a option; mutable equal : ('a -> 'a -> bool) option }
type 'a input = { src : 'a t; pending : 'a ref }
type group = { state : Engine.engine; mutable roots : (unit -> unit) list }
type 'a observer = {
  group : group; read : unit -> 'a; demand : unit -> unit;
  detach : unit -> unit; mutable live : bool
}

let record r action =
  if r.history_id <> 0 then (
    let e = r.engine in
    e.standing_count <- e.standing_count + 1;
    e.standing_log <- (e.meta,r.history_id,action) :: e.standing_log)

let check r =
  if r.engine != !Engine.e || r.broken || r.running then
    invalid_arg "Standing: wrong engine, failed or reentrant region"

let editor r =
  check r;
  if r.engine.stack <> [] then invalid_arg "Standing: editor operation inside a thunk"

let create ~clock =
  let engine = !Engine.e in
  if engine.stack <> [] then invalid_arg "Standing.create inside a thunk";
  {history_id=0; engine; clock=Engine.cell clock 0; boundary=Export; epoch=0; sealed=false; running=false;
   broken=false; buckets=[||]; buffer=[||]; used=0; dense=true; high=(-1); ready=[||]; sources=[]; count=0}

(* One bit per height. Every parent has a strictly higher rank, so while
   draining we never need to revisit a completed word. Use 16 bits per
   word to keep every operation within the portable OCaml int range. *)
let capacity = 16

let init_buckets r height seed =
  r.buffer <- Array.make capacity seed;
  r.buckets <- Array.make (height+1) [];
  r.ready <- Array.make (1 + (height lsr 4)) 0

let mark r rank =
  let w = rank lsr 4 in
  r.ready.(w) <- r.ready.(w) lor (1 lsl (rank land 15))

let push_bucket r j =
  if r.buckets.(j.rank) = [] then mark r j.rank;
  r.buckets.(j.rank) <- j :: r.buckets.(j.rank);
  r.high <- max j.rank r.high

(* Descending height puts the next job at the end. New ties go after
   old ties, preserving the bucket queue's last-in-first-out order. *)
let rec insert buffer j i =
  if i > 0 && buffer.(i-1).rank < j.rank then (
    buffer.(i) <- buffer.(i-1);
    insert buffer j (i-1))
  else buffer.(i) <- j

let spill r j =
  r.dense <- true;
  for i=0 to r.used-1 do push_bucket r r.buffer.(i) done;
  r.used <- 0;
  push_bucket r j

let enqueue j =
  if j.active then j.dirty <- true;
  if j.active && j.selected && not j.queued then (
    let r = j.region in
    j.queued <- true;
    if r.dense then push_bucket r j
    else if r.used = capacity then spill r j
    else (
      insert r.buffer j r.used;
      r.used <- r.used+1))

let cached t = Option.get t.cached
let height t = t.job.rank
let evaluations r = r.count

let make region children compute =
  editor region;
  if region.sealed then invalid_arg "Standing: sealed region";
  let rank = Stdlib.List.fold_left (fun h j -> max h (j.rank+1)) 0 children in
  let job = {region; rank; children; parents=[]; active=false; selected=true; dirty=true; queued=false;
             run=(fun () -> false)} in
  let t = {job; cached=None; equal=None} in
  job.run <- (fun () ->
    job.dirty <- false;
    region.count <- region.count+1;
    let v = compute () in
    match t.cached with
    | Some old when (match t.equal with None -> old == v | Some eq -> eq old v) -> false
    | _ -> t.cached <- Some v; true);
  t

let set_equal x equal =
  let r = x.job.region in
  editor r;
  if r.sealed then invalid_arg "Standing.set_equal: sealed region";
  x.equal <- Some equal

let input r v =
  let pending = ref v in
  {pending; src=make r [] (fun () -> !pending)}
let watch x = x.src

let set x v =
  let j = x.src.job in
  let r = j.region in
  editor r;
  if !(x.pending) != v then (
    x.pending := v;
    if j.active then (
      enqueue j;
      r.epoch <- r.epoch + 1;
      if r.boundary <> Local then (
        Engine.put r.clock r.epoch;
        if r.boundary = Listening then r.boundary <- Local)))

let import r read =
  let t = make r [] read in
  r.sources <- t.job :: r.sources;
  t

let map x ~f = make x.job.region [x.job] (fun () -> f (cached x))
let map2 x y ~f =
  if x.job.region != y.job.region then invalid_arg "Standing.map2: mixed regions";
  make x.job.region [x.job;y.job] (fun () -> f (cached x) (cached y))

let all = function
  | [] -> invalid_arg "Standing.all: empty"
  | x::_ as xs ->
      let r = x.job.region in
      let children = Stdlib.List.map (fun t ->
        if t.job.region != r then invalid_arg "Standing.all: mixed regions"; t.job) xs in
      make r children (fun () -> Stdlib.List.map cached xs)

let first_bit mask =
  let a = if mask land 255 = 0 then 8 else 0 in
  let b = if (mask lsr a) land 15 = 0 then a+4 else a in
  let c = if (mask lsr b) land 3 = 0 then b+2 else b in
  if (mask lsr c) land 1 = 0 then c+1 else c

(* At a fork no sibling can justify running a join above the next
   height. Stop after that single hop and queue its successors. This
   also bounds the call stack for nested forks. *)
let rec fan_out limit = function
  | [] -> ()
  | p :: rest ->
      (if p.selected && not p.queued &&
          (p.rank <= limit || (match p.children with [_] -> true | _ -> false))
       then (
         if p.run () then Stdlib.List.iter enqueue p.parents)
       else enqueue p);
      fan_out limit rest

(* A sole parent can inherit the original frontier. Taking a unary
   shortcut does not make another input to a later join ready. *)
let rec propagate limit j =
  if j.run () then
    match j.parents with
    | [p] when p.selected && not p.queued &&
        (p.rank <= limit || (match p.children with [_] -> true | _ -> false)) ->
        propagate limit p
    | [] -> ()
    | [p] -> enqueue p
    | parents -> fan_out (min limit (j.rank+1)) parents

let rec run_bucket r rank = function
  | [] -> ()
  | j :: rest ->
      j.queued <- false;
      let limit =
        if rest <> [] then -1
        else if r.high < 0 then max_int
        else rank + 1 in
      propagate limit j;
      run_bucket r rank rest

let drain_buckets r =
  let word = ref 0 in
  while !word lsl 4 <= r.high do
    let bits = r.ready.(!word) in
    if bits = 0 then incr word else (
      let i = (!word lsl 4) + first_bit bits in
      r.ready.(!word) <- bits land (bits-1);
      let jobs = r.buckets.(i) in
      r.buckets.(i) <- [];
      if i = r.high then r.high <- -1;
      run_bucket r i jobs)
  done;
  r.high <- -1

(* Opening goes straight to buckets. Later batches start small. A
   spill, even during propagation, moves all remaining work to buckets
   until the current drain finishes. Stale slots only reference jobs
   already retained by the fixed graph. *)
let drain r =
  while r.used > 0 do
    let i = r.used-1 in
    let j = r.buffer.(i) in
    r.used <- i;
    j.queued <- false;
    let limit =
      if i=0 then max_int
      else if r.buffer.(i-1).rank = j.rank then -1
      else j.rank+1 in
    propagate limit j
  done;
  if r.dense then (
    drain_buckets r;
    r.dense <- false)

let settle_checked r result =
  r.running <- true;
  try
    if r.boundary <> Local then ignore (Engine.get r.clock);
    (* Refresh every imported observation to rebuild this thunk's trace.
       Owned inputs are queued directly by set. *)
    Stdlib.List.iter enqueue r.sources;
    drain r;
    r.running <- false;
    cached result
  with exn ->
    r.running <- false; r.broken <- true; raise exn

let settle r result =
  check r;
  record r History.Read;
  settle_checked r result

(* Register each parent once, even when map2 or all repeats a child.
   Finish recursion before linking so any earlier link for this parent
   is still at the head of that child's list. *)
let link j =
  Stdlib.List.iter (fun child ->
    match child.parents with
    | p :: _ when p == j -> ()
    | _ -> child.parents <- j :: child.parents) j.children

let seal result =
  let r = result.job.region in
  editor r;
  if r.sealed then invalid_arg "Standing: already exported";
  r.sealed <- true;
  init_buckets r (height result) result.job;
  let rec activate j =
    if not j.active then (
      j.active <- true;
      Stdlib.List.iter activate j.children;
      link j;
      enqueue j) in
  activate result.job;
  r.sources <- Stdlib.List.rev (Stdlib.List.filter (fun j -> j.active) r.sources)

let thunk ~name result =
  let r = result.job.region in
  seal result;
  Engine.thunk name (fun () -> settle r result) ()

(* Each ordinary export needs its own read trace. Retain the union of
   both dependency sets, but only schedule work for the current force. *)
let pair ~left ~right a b =
  let r = a.job.region in
  editor r;
  if b.job.region != r || r.sealed || Symbol.equal left right then
    invalid_arg "Standing.pair: mixed regions, sealed region or duplicate name";
  r.sealed <- true;
  init_buckets r (max (height a) (height b)) a.job;
  let rec wire j =
    if not j.active then (
      j.active <- true;
      j.selected <- false;
      Stdlib.List.iter wire j.children;
      link j) in
  wire a.job;
  wire b.job;
  r.sources <- Stdlib.List.rev (Stdlib.List.filter (fun j -> j.active) r.sources);
  let export name result =
    let jobs = ref [] in
    let rec visit j =
      if not j.selected then (
        j.selected <- true;
        jobs := j :: !jobs;
        Stdlib.List.iter visit j.children) in
    visit result.job;
    let clear () = Stdlib.List.iter (fun j -> j.selected <- false) !jobs in
    clear ();
    Engine.thunk name (fun () ->
      check r;
      Fun.protect ~finally:clear (fun () ->
        Stdlib.List.iter (fun j ->
          j.selected <- true;
          if j.dirty then enqueue j) !jobs;
        settle r result)) () in
  let x = export left a in
  x, export right b

let group () = { state = !Engine.e; roots=[] }

let outside g =
  if g.state != !Engine.e || g.state.stack <> [] then
    invalid_arg "Standing: observation requires the original editor"

let register ?region group read detach =
  outside group;
  let demand () =
    Option.iter (fun r -> record r History.Stabilize) region;
    ignore (read ()) in
  (try ignore (read ()) with exn -> detach (); raise exn);
  let read = match region with None -> read
    | Some r -> (fun () -> record r History.Value; read ()) in
  group.roots <- demand :: group.roots;
  {group; read; demand; detach; live=true}

(* A terminal observer has no outward DCG edge. Without imports, every
   wake-up comes from set and is already in the region queue. *)
let observe_local group result =
  outside group;
  let r = result.job.region in
  if r.sources <> [] then invalid_arg "Standing.observe_local: imported source";
  seal result;
  r.boundary <- Local;
  let read () =
    check r;
    if r.high < 0 && r.used = 0 then cached result else settle_checked r result in
  register ?region:(if r.history_id = 0 then None else Some r) group read ignore

(* Fuse the export into each ordinary reader. Each gets its own clock
   edge. A single put signals all readers, including those that wait
   across several intervening stabilizations. *)
let observe_reader group result =
  let observer = observe_local group result in
  let r = result.job.region in
  let read () =
    check r;
    record r History.Read;
    r.boundary <- Listening;
    if r.high < 0 && r.used = 0 then (
      ignore (Engine.get r.clock);
      cached result)
    else settle_checked r result in
  read, observer

(* The named export is a second demand path. Its ordinary clock read
   arms one notification. Once signaled it cannot need another until
   its next evaluation, even if the editor settles the queue first. *)
let observe_export group ~name result =
  let observer = observe_local group result in
  let r = result.job.region in
  let root = Engine.thunk name (fun () ->
    r.boundary <- Listening;
    settle r result) () in
  root, observer

let observe group root = register group (fun () -> Engine.force root) ignore

let release obs =
  outside obs.group;
  if obs.live then (
    obs.live <- false;
    obs.detach ();
    obs.group.roots <- Stdlib.List.filter (fun f -> f != obs.demand) obs.group.roots)

let stabilize group =
  outside group;
  match group.roots with
  | [] -> ()
  | [demand] -> demand ()
  | roots -> Stdlib.List.iter (fun demand -> demand ()) (Stdlib.List.rev roots)

let value obs =
  if not obs.live then invalid_arg "Standing: released observer";
  outside obs.group;
  obs.read ()

(* A destination-passing loop is already topologically ordered. Only
   the schedule is fixed. Keep every step's dynamic trace in Adapton. *)
module Pending = Set.Make (Int)

let loop group ~name ?(k=0) items ~init f =
  outside group;
  let module H = Engine.Standing_readers in
  let state = group.state in
  let readers = match state.standing with
    | Some table -> table
    | None -> H.create (Array.length items) in
  let _, steps = Loop.prepare ~name ~k items ~init f in
  let pending = ref Pending.empty and running = ref false in
  let first = ref true and current = ref (-1) and failed = ref false in
  let enqueue i () =
    if !running && i <= !current then
      failed := true;
    if not !first then pending := Pending.add i !pending in
  let run i =
    current := i;
    Engine.force steps.(i);
    if !failed then invalid_arg "Standing.loop: write to a settled step" in
  let demand () =
    if !failed || !running then invalid_arg "Standing.loop: failed or reentrant demand";
    running := true;
    current := -1;
    try
      if !first then (
        for i=0 to Array.length steps-1 do run i done;
        first := false)
      else
        while not (Pending.is_empty !pending) do
          let i = Pending.min_elt !pending in
          pending := Pending.remove i !pending;
          run i
        done;
      running := false
    with exn ->
      failed := true;
      running := false;
      raise exn in
  let detach () =
    Array.iter (fun step -> H.remove readers (Engine.thunk_name step)) steps;
    if H.length readers=0 then state.standing <- None in
  Array.iteri (fun i step ->
    H.add readers (Engine.thunk_name step) (enqueue i)) steps;
  state.standing <- Some readers;
  register group demand detach

module Byte_blocks = struct
  type layout_error = Empty | Invalid_width
  type publish_error = Invalid_index of int | Unsealed
  type writer = {
    owner: region; data: bytes; width: int; inputs: string input array;
    seen: bool array; touched: int array; id: int
  }

  let create owner ~data ~width =
    let length = String.length data in
    if length = 0 then Error Empty
    else if width <= 0 then Error Invalid_width
    else (
      editor owner;
      if owner.sealed then invalid_arg "Byte_blocks.create after seal";
      let count = 1 + (length-1)/width in
      let inputs = Array.init count (fun j ->
        let lo = j*width in
        input owner (String.sub data lo (min width (length-lo)))) in
      let id = if owner.engine.history_on then owner.engine.standing_count+1 else 0 in
      if id <> 0 then (
        if owner.history_id = 0 then owner.history_id <- id;
        record owner (History.Block_create (id,length,width)));
      Ok {owner; data=Bytes.of_string data; width; inputs; id;
          seen=Array.make count false; touched=Array.make count 0})

  let leaves w = Array.map watch w.inputs

  let publish w edits =
    editor w.owner;
    let n = Bytes.length w.data in
    let rec invalid i =
      if i = Array.length edits then None
      else let pos,_ = edits.(i) in
        if pos < 0 || pos >= n then Some pos else invalid (i+1) in
    if not w.owner.sealed then (
      if w.id <> 0 then record w.owner (History.Block_reject (w.id,None));
      Error Unsealed)
    else match invalid 0 with
    | Some pos ->
      if w.id <> 0 then record w.owner (History.Block_reject (w.id,Some pos));
      Error (Invalid_index pos)
    | None ->
      let count = ref 0 in
      Array.iter (fun (pos,v) ->
        let j = pos / w.width in
        if not w.seen.(j) then (
          w.seen.(j) <- true;
          w.touched.(!count) <- j;
          incr count);
        Bytes.set w.data pos v) edits;
      let unchanged = ref [] in
      for i = 0 to !count - 1 do
        let j = w.touched.(i) in
        let lo = j*w.width in
        let block = Bytes.sub_string w.data lo (min w.width (n-lo)) in
        if w.id <> 0 && block = !(w.inputs.(j).pending) then unchanged := j :: !unchanged;
        set w.inputs.(j) block;
        w.seen.(j) <- false
      done;
      if w.id <> 0 then (
        let positions = Array.map fst edits in
        let blocks = Array.to_list (Array.sub w.touched 0 !count) in
        record w.owner (History.Block_publish
          (w.id,Array.to_list positions,blocks,Stdlib.List.rev !unchanged)));
      Ok ()
end
