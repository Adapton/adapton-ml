(** Experimental, fixed, pure DAG behind ordinary named thunks.
    Build in the editor. Use immutable values. Map functions must be pure
    and must not use the engine. An import may read cells and force
    upstream thunks, but must not write or depend on the export.
    Reserve all supplied names for the lifetime of the region. *)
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

(** Two independently forceable outputs of one fixed region. Reserve
    distinct names. Each refresh scans the selected dependency set.
    Inactive work remains cached and may be marked dirty. *)
val pair : left:Symbol.t -> right:Symbol.t -> 'a t -> 'b t ->
  'a Engine.thunk * 'b Engine.thunk

(** Observations belong to an editor group. Registration forces the root.
    Ordinary thunks may be observed as well. *)
val group : unit -> group
val observe : group -> 'a Engine.thunk -> 'a observer

(** Seal an input-only graph for a terminal editor observation.
    No imports or ordinary thunk export. [value] settles pending edits
    even before stabilization. Release ends automatic refresh. *)
val observe_local : group -> 'a t -> 'a observer

(** Observe an input-only region directly and also provide an ordinary
    named thunk. Its first force installs a clock dependency. The next
    input change signals it once, until it is forced again. The thunk
    remains usable after release. Reserve a unique export name. *)
val observe_export : group -> name:Symbol.t -> 'a t -> 'a Engine.thunk * 'a observer

(** Owned inputs only. Calling the reader inside an ordinary thunk records
    a direct clock read. The first reader after a write can settle pending
    work, even after the observer is released. Unlike a named export,
    each reader re-evaluates on a changed clock even for equal output. *)
val observe_reader : group -> 'a t -> (unit -> 'a) * 'a observer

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

(** Fixed byte sequences with private editable inputs. Publication validates
    all positions first, then submits one snapshot per touched block.
    Reads can settle pending work. No rollback on engine failure. *)
module Byte_blocks : sig
  type writer
  type layout_error = Empty | Invalid_width
  type publish_error = Invalid_index of int | Unsealed
  val create : region -> data:string -> width:int -> (writer, layout_error) result
  val leaves : writer -> string t array
  val publish : writer -> (int * char) array -> (unit, publish_error) result
end
