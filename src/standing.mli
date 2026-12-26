(** Experimental, fixed, pure DAG behind one ordinary named thunk.
    Build in the editor. Use immutable values. Map functions must be pure
    and must not use the engine. An import may read cells and force
    upstream thunks, but must not write or depend on the export.
    Reserve both supplied names for the lifetime of the region. *)
type region
type 'a t
type 'a input
type group
type 'a observer

val create : clock:Symbol.t -> region
val input : region -> 'a -> 'a input
val watch : 'a input -> 'a t
val set : 'a input -> 'a -> unit
val import : region -> (unit -> 'a) -> 'a t
val map : 'a t -> f:('a -> 'b) -> 'b t
val map2 : 'a t -> 'b t -> f:('a -> 'b -> 'c) -> 'c t
val all : 'a t list -> 'a list t
(* Before sealing, choose an equality that implies interchangeability
    for every consumer. Default is physical equality. *)
val set_equal : 'a t -> ('a -> 'a -> bool) -> unit
val height : 'a t -> int

(** Seal the graph. Only ancestors of this output participate.
    Use [map2] to bundle several results sharing a single demand. *)
val thunk : name:Symbol.t -> 'a t -> 'a Engine.thunk

(** Observations belong to an editor group. Registration forces the root.
    Ordinary thunks may be observed as well. *)
val group : unit -> group
val observe : group -> 'a Engine.thunk -> 'a observer
val release : 'a observer -> unit

(** End a batch by forcing live roots in registration order. A regular
    force always works, including before stabilize. *)
val stabilize : group -> unit
val value : 'a observer -> 'a

(** Diagnostic count of source and map evaluations since creation. *)
val evaluations : region -> int

(** Observe a destination-passing loop in source order. Uses Loop's
    step thunks and destinations with a fixed schedule instead of its
    traversal tree. The step function may read dynamic dependencies
    and publish to later steps. Use unique symbols, reserve the loop's
    names, never write backwards, and edit cells via put or poke.
    Registration runs all steps. Stabilization forces signaled chunks
    in order, including those signaled by earlier steps. *)
val loop : group -> name:Symbol.t -> ?k:int -> (Symbol.t * 'x) array ->
  init:'s -> ('s Engine.cell -> Symbol.t -> 'x -> 's) -> unit observer
