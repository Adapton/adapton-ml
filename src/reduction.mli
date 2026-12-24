(** Ordered reductions over a fixed array of independently memoized inputs. *)
type 'a t

(** [make ~name ~empty ~leaf ~combine items] installs ordinary thunks without
    evaluating callbacks. Give each live plan a distinct name in its space
    and each input a distinct symbol within the plan. Duplicate input names
    raise [Invalid_argument] before the graph changes.

    Each nonempty range splits at its floor midpoint. The left result is
    demanded before the right. Use an associative [combine] for agreement
    with other groupings. [empty] is used only for the empty array.

    The layout is fixed at construction. Change cells read by the callbacks
    to edit the computation. Reusing a plan name can replace its thunks. *)
val make :
  name:Symbol.t -> empty:'a -> leaf:('x -> 'a) ->
  combine:('a -> 'a -> 'a) -> (Symbol.t * 'x) array -> 'a t

(** Demand the current answer. A caller inside a thunk depends on the root. *)
val run : 'a t -> 'a
