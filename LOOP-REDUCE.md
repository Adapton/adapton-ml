# Ordered reduction with Loop.reduce

This experimental OCaml helper uses the existing Loop engine. The v8 standard covers counters and checkpoints. The reduction schedule and spatial design questions below remain local experiments.

[Report 019](https://adapton.github.io/adapton-reports/019/#build-results) builds an index from chunks of rectangles. A sequential accumulator makes a front edit change every later prefix. A balanced reduction makes each partial index depend only on its own chunk. Only ancestors of changed results need to merge again.

```ocaml
open Adapton

let sum inputs =
  Loop.reduce ~name:(Symbol.text "sum") ~empty:0
    ~leaf:get ~combine:( + ) inputs

let () =
  let x = cell (Symbol.text "x") 4 in
  let y = cell (Symbol.text "y") 7 in
  let plan = sum [|Symbol.nat 0, x; Symbol.nat 1, y|] in
  assert (Loop.run plan = 11);
  put x 8;
  assert (Loop.run plan = 15)
```

Choose the abstraction by the input and the dependencies.

| Operation | Input | What one step reads |
| --- | --- | --- |
| `Loop.make` | An ordered sequence | The previous destination when the step needs it |
| `Loop.reduce` | Fixed, distinctly named chunks | A chunk's own inputs, or two child destinations |
| `Level_tree.reduce_up` | An existing level tree | Both children at a memoized branch. An immediate leaf has no separate thunk |

In the two-leaf test, changing the left input invokes one leaf callback in `Loop.reduce` and two in `reduce_up`. Both give the same answer. The extra leaf destinations cost space. Test their value on expensive chunks before adopting the helper.

## Schedule and dependencies

Split each nonempty interval at the floor midpoint until each leaf holds one input. Emit the left subtree, right subtree, then merge. A leaf step uses the input symbol tagged `partial`. A merge uses the first symbol of the right subtree tagged `merge`. The completed plan runs under the caller's Loop name at k = 0. The Loop scheduling tree and the reduction tree have different roles.

A leaf reads no predecessor. A merge gets the left destination and then the preceding destination (the right child). Ordinary Loop writes the result. For n positive inputs this gives n leaves and n − 1 merges. Empty input returns the supplied empty result. An unchanged partial result stops propagation. A single edit can change one leaf and at most ⌈log₂ n⌉ merges when the leaf inputs are independent. The work inside each callback and equality check still matters.

- [x] Check empty, singleton, duplicate names, noncommutative order, odd sizes, repeated demand, equal output, endpoint and interior changes, and two edits sharing ancestors in OCaml.
- [ ] Decide whether to expose this constructor or keep it as a library idiom. Decide how callers should address replacements when internal steps occupy positions.
- [ ] Compare the same inputs with `reduce_up` for time, retained space and callback counts. Include edits that split or remove a chunk before specifying dynamic layouts.
- [ ] Agree on symbol derivation and evaluation order. Capture complete histories for the small cases in each Core language, with no timing thresholds.

## Open questions for quadtree construction

[Report 018](https://adapton.github.io/adapton-reports/018/) studies spatial queries. [Report 019](https://adapton.github.io/adapton-reports/019/) studies construction. Keep the following decisions open until we can compare the alternatives.

- **Geometry.** Start with a fixed origin, integer axis-aligned rectangles and disks. Specify boundary ownership, touching, coincident objects, exclusions for self queries and exact distance ties by object ID. Include point and shape intersections and demand for successive nearest neighbors by shortest distance between filled shapes.
- **Naming.** Compare fixed spatial paths with chunk-local partial indexes. Test objects that straddle one or both seams and disks crossing both axes that miss the origin.
- **Canonicality.** Separate agreement on answers from agreement on representation and construction history. Compare fresh construction, ordered reduction and explicit maintenance under insertion, removal, replacement and permutation. Check equal final scenes reached by different histories.
- **Demand and cost.** Include empty buckets that later acquire an object, obsolete readers, changes that preserve the nearest result, and short versus full demand. Measure bucket joins, reads, allocation and retained space before choosing a layout. Keep large performance workloads separate from portable history fixtures.
