(* The engine: named cells and thunks in a demanded computation graph (DCG), repaired after an edit by change
   propagation, as adapton-rs's (src/lib.rs) and Fumola's performance mode: for each name, the newest node only; a
   replaced thunk's trace leaves the graph with it.

   A program puts values into named cells and suspends computations as named thunks. Forcing a thunk runs it and
   records what it read (cells it gets, thunks it forces) as edges of the graph. Changing a cell marks the edges that
   read it (signal); forcing again repairs: it walks the thunk's trace in order (Algorithm 1 of Hammer et al.,
   "Incremental computation with names", OOPSLA 2015), reruns only the thunks whose inputs really changed, and reuses
   every other result.

   Values are any OCaml data. Equality, which decides whether a value changed, is OCaml's structural [compare], which
   stops early at physically equal parts; a value that holds a closure is equal only to one holding the same closure.
   A thunk is a function and its argument (as in adapton-rs: a put must compare the thunk it puts with the one under
   its name, and OCaml closures cannot be compared): the same thunk is the same function, physically, applied to an
   equal argument. Top-level functions are static, so passing a top-level function keeps a thunk's identity across
   puts; a closure made afresh never matches, and its thunk reruns on every put (correct, but no reuse).

   The engine's state is persistent maps in one reference, so [scratch] saves and restores it in O(1). Everything is
   single-threaded, as Fumola's is. *)

module SM = Map.Make (Symbol)
module IM = Map.Make (Int)
module IS = Set.Make (Int)

type value = Obj.t

(* equal values: physically, or by structural comparison (which stops early at physically equal parts); a closure
   compared with a different one is a different value *)
let same_value (a : value) (b : value) = a == b || (try compare a b = 0 with Invalid_argument _ -> false)

(* a thunk's body: its function and argument, kept apart so that two bodies can be compared *)
type body = { f : Obj.t; arg : Obj.t; run : unit -> value }

let same_body a b = a.f == b.f && same_value a.arg b.arg

type alloc = A_cell of value | A_thunk of body * Symbol.t option

type action =
  | Get of value  (** a cell read, with the value seen *)
  | Force of value option  (** a thunk forced, with the result seen ([None] while the force is under way) *)
  | Put of alloc
      (** an allocation: a put under this name, with what it put. Never misaligned by a change of value: an
          allocation is no observation of what the name later holds. *)

type edge = {
  source : Symbol.t option;  (** the thunk whose trace this edge is in; [None] for the top level *)
  target : Symbol.t;
  action : action;
  signaled : bool;  (** marked by a change upstream; cleared when a repair finds the value seen still holds *)
}

type thunk_node = { body : body; space : Symbol.t option; result : value option; trace : int array }
type node = N_cell of value | N_thunk of thunk_node
type frame = { node : Symbol.t; ftrace : int list (* newest first *); saved_space : Symbol.t option }

type engine = {
  nodes : node SM.t;
  edges : edge IM.t;
  readers : IS.t SM.t;  (** every edge that reads a node, in the order made *)
  top_edges : int SM.t;  (** the top level's newest edge to each target: the only one that matters *)
  next_edge : int;
  stack : frame list;
  space : Symbol.t option;
}

let empty =
  { nodes = SM.empty; edges = IM.empty; readers = SM.empty; top_edges = SM.empty; next_edge = 0; stack = []; space = None }

let e = ref empty

(** What the engine has done since [reset_stats]: counts that measure a repair. *)
type stats = {
  mutable puts : int;  (** cells and thunks put (matched or not) *)
  mutable gets : int;  (** cell reads *)
  mutable forces : int;  (** thunk forces *)
  mutable misses : int;  (** thunk bodies run because the thunk had no result (Fumola's [forceBeginCacheMiss]) *)
  mutable reevaluations : int;  (** thunk bodies run because a repair found an input changed *)
  mutable reuses : int;  (** forces answered from a cached result, every input unchanged *)
}

let st = { puts = 0; gets = 0; forces = 0; misses = 0; reevaluations = 0; reuses = 0 }
let stats () = { st with puts = st.puts }

let reset_stats () =
  st.puts <- 0; st.gets <- 0; st.forces <- 0; st.misses <- 0; st.reevaluations <- 0; st.reuses <- 0

let log_on = Sys.getenv_opt "ADAPTON_LOG" = Some "1"
let fail fmt = Printf.ksprintf failwith ("adapton_ml: " ^^ fmt)

(* ---- the graph *)

let resolve name = match !e.space with None -> name | Some space -> Symbol.call space name

let readers_of g t = match SM.find_opt t g.readers with Some s -> s | None -> IS.empty

let remove_edge g id =
  match IM.find_opt id g.edges with
  | None -> g
  | Some edge ->
      let readers =
        match SM.find_opt edge.target g.readers with
        | Some s -> SM.add edge.target (IS.remove id s) g.readers
        | None -> g.readers
      in
      { g with edges = IM.remove id g.edges; readers }

let new_edge target action =
  let g = !e in
  let id = g.next_edge in
  let source, stack, g =
    match g.stack with
    | f :: rest -> (Some f.node, { f with ftrace = id :: f.ftrace } :: rest, g)
    | [] ->
        (* the top level's newest edge to each target replaces the earlier ones *)
        let g = match SM.find_opt target g.top_edges with Some old -> remove_edge g old | None -> g in
        (None, [], { g with top_edges = SM.add target id g.top_edges })
  in
  e :=
    {
      g with
      next_edge = id + 1;
      stack;
      readers = SM.add target (IS.add id (readers_of g target)) g.readers;
      edges = IM.add id { source; target; action; signaled = false } g.edges;
    };
  id

let alloc_of = function N_cell v -> A_cell v | N_thunk t -> A_thunk (t.body, t.space)

let alloc_same a n =
  match (a, n) with
  | A_cell x, N_cell y -> same_value x y
  | A_thunk (b, s), N_thunk t -> Option.equal Symbol.equal s t.space && same_body b t.body
  | _ -> false

let edge_signaled g id = match IM.find_opt id g.edges with Some x -> x.signaled | None -> false

(* whether the thunk under [id] has a signaled edge in its trace *)
let thunk_dirty g id =
  match SM.find_opt id g.nodes with
  | Some (N_thunk t) -> Array.exists (edge_signaled g) t.trace
  | _ -> false

let set_signaled id b =
  let g = !e in
  match IM.find_opt id g.edges with
  | Some x when x.signaled <> b -> e := { g with edges = IM.add id { x with signaled = b } g.edges }
  | _ -> ()

(* Signaling, as Fumola's and adapton-rs's: from the node a put changed, mark each reader edge that is not already
   marked and whose recorded action is misaligned with the new contents, then go on through each marked edge's source.
   A Get is misaligned only when the value it saw differs from the new one; a Force always is; a Put when it allocated
   something other than what the name holds now (Nominal Adapton's dirtied allocation edges). Past the first hop only
   forces are followed: a marked edge's source is a thunk whose result may now differ, and only its forcers observed
   that. An edge already marked stops the walk: every edge into its source is marked already. *)
let signal target (fresh : value option) =
  let now = SM.find_opt target !e.nodes in
  let work = Stack.create () in
  Stack.push (target, false) work;
  while not (Stack.is_empty work) do
    let t, forces_only = Stack.pop work in
    IS.iter
      (fun id ->
        match IM.find_opt id !e.edges with
        | Some edge when not edge.signaled ->
            let misaligned =
              match edge.action with
              | Get seen -> (not forces_only) && (match fresh with None -> true | Some n -> not (same_value seen n))
              | Force _ -> true
              | Put a -> (not forces_only) && (match now with Some n -> not (alloc_same a n) | None -> false)
            in
            if misaligned then begin
              set_signaled id true;
              if log_on then
                Printf.eprintf "signal edge %d -> %s from %s\n" id (Symbol.to_string t)
                  (match edge.source with Some s -> Symbol.to_string s | None -> "top");
              match edge.source with Some src -> Stack.push (src, true) work | None -> ()
            end
        | _ -> ())
      (readers_of !e t)
  done

(* put [node] under [id]: nothing if the same is there already (but an allocation edge, inside a thunk); else the old
   one (and a thunk's trace) replaced, and its readers signaled *)
let put_node id node =
  let g = !e in
  let in_thunk = g.stack <> [] in
  let existed, same =
    match SM.find_opt id g.nodes with
    | None -> (false, false)
    | Some old ->
        let same =
          match (old, node) with
          | N_cell a, N_cell b -> same_value a b
          | N_thunk a, N_thunk b -> Option.equal Symbol.equal a.space b.space && same_body a.body b.body
          | _ -> false
        in
        if not same then (
          match old with
          | N_thunk t -> e := Array.fold_left remove_edge !e t.trace
          | N_cell _ -> ());
        (true, same)
  in
  if log_on then
    Printf.eprintf "put %s: %s\n" (Symbol.to_string id) (if same then "same, kept" else if existed then "replaced" else "new");
  if same then (if in_thunk then ignore (new_edge id (Put (alloc_of node))))
  else begin
    e := { !e with nodes = SM.add id node !e.nodes };
    if in_thunk then ignore (new_edge id (Put (alloc_of node)));
    if existed then signal id (match node with N_cell v -> Some v | N_thunk _ -> None)
  end

(* ---- handles *)

(** A named cell holding an ['a] (Fumola: a pointer to a value, made by [name := value]). *)
type 'a cell = { cell_name : Symbol.t }

(** A named thunk returning an ['a] (Fumola: a pointer to a thunk, made by [name := thunk { .. }]). *)
type 'a thunk = { thunk_name : Symbol.t }

let cell_name c = c.cell_name
let thunk_name t = t.thunk_name

(* ---- the API *)

(** [cell name v]: put [v] in the cell named [name] in the current space (Fumola: [name := v]). If the cell already
    holds an equal value nothing changes; otherwise it is overwritten, and everything that read it is marked. *)
let cell (name : Symbol.t) (v : 'a) : 'a cell =
  let id = resolve name in
  put_node id (N_cell (Obj.repr v));
  st.puts <- st.puts + 1;
  { cell_name = id }

(** [put c v]: a new value in a cell through its handle (Fumola: [c := v] with [c] a pointer). *)
let put (c : 'a cell) (v : 'a) =
  put_node c.cell_name (N_cell (Obj.repr v));
  st.puts <- st.puts + 1

(** [get c]: read a cell (Fumola: [@c]), recording the read as an edge of the current thunk (or of the top level). *)
let get (c : 'a cell) : 'a =
  let v =
    match SM.find_opt c.cell_name !e.nodes with
    | Some (N_cell v) -> v
    | Some (N_thunk _) -> fail "get of `%s`, a thunk; force it" (Symbol.to_string c.cell_name)
    | None -> fail "get of `%s`, which no cell is named" (Symbol.to_string c.cell_name)
  in
  ignore (new_edge c.cell_name (Get v));
  st.gets <- st.gets + 1;
  Obj.obj v

(** [thunk name f arg]: put a thunk named [name] in the current space (Fumola: [name := thunk { body }]); forcing it
    runs [f arg] within this space. If the name already holds a thunk with the same function and an equal argument,
    that thunk is kept, with its result; otherwise it is replaced, and everything that forced it is marked. *)
let thunk (name : Symbol.t) (f : 'a -> 'b) (arg : 'a) : 'b thunk =
  let id = resolve name in
  let body = { f = Obj.repr f; arg = Obj.repr arg; run = (fun () -> Obj.repr (f arg)) } in
  put_node id (N_thunk { body; space = !e.space; result = None; trace = [||] });
  st.puts <- st.puts + 1;
  { thunk_name = id }

let thunk_node id =
  match SM.find_opt id !e.nodes with
  | Some (N_thunk t) -> t
  | Some (N_cell _) -> fail "force of `%s`, a cell; get it" (Symbol.to_string id)
  | None -> fail "force of `%s`, which no thunk is named" (Symbol.to_string id)

let rec compute id : value =
  let t = thunk_node id in
  match t.result with
  | Some r when clean t.trace ->
      if log_on then Printf.eprintf "force %s: cached, clean\n" (Symbol.to_string id);
      st.reuses <- st.reuses + 1;
      r
  | Some _ ->
      if log_on then Printf.eprintf "force %s: re-evaluated\n" (Symbol.to_string id);
      st.reevaluations <- st.reevaluations + 1;
      evaluate id
  | None ->
      if log_on then Printf.eprintf "force %s: fresh\n" (Symbol.to_string id);
      st.misses <- st.misses + 1;
      evaluate id

(* Algorithm 1's walk of a trace: true if every edge still holds, each marked one checked, in order, and realigned.
   Nominal Adapton's all-clean-out: a walk can be overtaken by a re-allocation further along it that signals an edge
   it already passed; then it walks again. *)
and clean trace =
  clean_once trace && ((not (Array.exists (edge_signaled !e) trace)) || clean trace)

and clean_once trace =
  let n = Array.length trace in
  let rec go i =
    i >= n
    ||
    let id = trace.(i) in
    match IM.find_opt id !e.edges with
    | None -> false
    | Some edge when not edge.signaled -> go (i + 1)
    | Some edge ->
        let holds =
          match edge.action with
          | Get seen -> (
              match SM.find_opt edge.target !e.nodes with Some (N_cell now) -> same_value now seen | _ -> false)
          | Force (Some seen) ->
              (match SM.find_opt edge.target !e.nodes with Some (N_thunk _) -> true | _ -> false)
              && same_value (compute edge.target) seen
              && not (thunk_dirty !e edge.target)
          | Force None -> false
          | Put a -> ( match SM.find_opt edge.target !e.nodes with Some n -> alloc_same a n | None -> false)
        in
        holds
        && begin
             set_signaled id false;
             go (i + 1)
           end
  in
  go 0

and evaluate id : value =
  let t = thunk_node id in
  if Stdlib.List.exists (fun f -> Symbol.equal f.node id) !e.stack then fail "`%s` forces itself" (Symbol.to_string id);
  e := Array.fold_left remove_edge !e t.trace;
  e := { !e with stack = { node = id; ftrace = []; saved_space = !e.space } :: !e.stack; space = t.space };
  let v =
    try t.body.run ()
    with ex ->
      (match !e.stack with f :: rest -> e := { !e with stack = rest; space = f.saved_space } | [] -> ());
      raise ex
  in
  (match !e.stack with
  | f :: rest ->
      let trace = Array.of_list (Stdlib.List.rev f.ftrace) in
      let nodes =
        match SM.find_opt id !e.nodes with
        | Some (N_thunk t) -> SM.add id (N_thunk { t with result = Some v; trace }) !e.nodes
        | _ -> !e.nodes
      in
      e := { !e with stack = rest; space = f.saved_space; nodes }
  | [] -> fail "the stack");
  v

(** [force t]: a thunk's result (Fumola: [force t]), computed now, repaired, or reused, and the force recorded. *)
let force (t : 'a thunk) : 'a =
  let eid = new_edge t.thunk_name (Force None) in
  let v = compute t.thunk_name in
  (* a thunk dirtied while it ran (a later re-evaluation re-allocated a name it had already used) ends with a signaled
     edge in its trace; its demand edge stays signaled, so its forcer does not take the value as aligned (Nominal
     Adapton's all-clean-out) *)
  let g = !e in
  let dirty = thunk_dirty g t.thunk_name in
  (match IM.find_opt eid g.edges with
  | Some edge -> e := { g with edges = IM.add eid { edge with action = Force (Some v); signaled = dirty } g.edges }
  | None -> ());
  st.forces <- st.forces + 1;
  Obj.obj v

(** [memo name f arg]: put a thunk and force it (Fumola: [force (name := thunk { body })]). *)
let memo name f arg = force (thunk name f arg)

(** [within_space s f]: run [f] with the current space extended by [s] (Fumola: [do within space s { .. }]): every
    name put inside is taken within it, [s(name)]. *)
let within_space (space : Symbol.t) (f : unit -> 'r) : 'r =
  let saved = !e.space in
  e := { !e with space = Some (match saved with None -> space | Some outer -> Symbol.call outer space) };
  match f () with
  | r ->
      e := { !e with space = saved };
      r
  | exception ex ->
      e := { !e with space = saved };
      raise ex

(** The current space (Fumola: [A.here()]). *)
let here () = !e.space

(** Read a cell without recording an edge (Fumola: [A.peek]). *)
let peek (c : 'a cell) : 'a option =
  match SM.find_opt c.cell_name !e.nodes with Some (N_cell v) -> Some (Obj.obj v) | _ -> None

(** A thunk's cached result, if any, without forcing it or recording an edge. *)
let peek_thunk (t : 'a thunk) : 'a option =
  match SM.find_opt t.thunk_name !e.nodes with
  | Some (N_thunk { result = Some v; _ }) -> Some (Obj.obj v)
  | _ -> None

(** Write a cell without signaling its readers (Fumola: [A.poke]). *)
let poke (c : 'a cell) (v : 'a) = e := { !e with nodes = SM.add c.cell_name (N_cell (Obj.repr v)) !e.nodes }

(** [scratch f]: run [f], then put the graph back as it was (Fumola: [A.scratch]). O(1): the maps are persistent. *)
let scratch (f : unit -> 'r) : 'r =
  let saved = !e in
  match f () with
  | r ->
      e := saved;
      r
  | exception ex ->
      e := saved;
      raise ex

(** Start the engine afresh: no nodes, no edges (Fumola: [A.reset()]). Statistics are kept. *)
let reset () = e := empty

(** The graph's size: (nodes, edges). *)
let graph_size () = (SM.cardinal !e.nodes, IM.cardinal !e.edges)
