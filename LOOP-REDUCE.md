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

## What can be specialized?

[Report 33](https://adapton.github.io/adapton-reports/033/) separates a fixed layout from proof that a name is private. Here the midpoint tree fixes the order of the combines. Ordinary Loop adds a second tree to schedule the steps, with a named destination at every step. The two trees need not follow the same paths.

Compare the Loop schedule with a direct midpoint tree of ordinary thunks before changing the engine. Both memoize independent leaves. A third control uses `Level_tree.reduce_up` with the same grouping but immediate leaves. The Fixed tree changes the engine too. Settled and Indexed use flat rows and rely on the stronger assumptions of the [fixed reduction study](https://github.com/Adapton/adapton-reports/tree/main/reports/032/reductions).

Run `python3 tools/report030/loop_reductions.py 512 1` with the dependencies in [the workflow](.github/workflows/loop_reductions.yml). It reuses the existing 16-row workload, checks every output against a fresh sum and compares edit and answer traces across native OCaml and Chrome. Compare widths 32 and 512 with one and eight edits per row through batch 128. Each eighth batch changes quantized inputs. Addition makes this a scheduling test. Keep the ordered concatenation regression for noncommutative combines.

For a local pilot on OCaml 5.3, width 512 and one edit per row, the first value-changing batch on seed 17 had 160 reevaluations on both Loop and the ordinary direct tree. Loop signaled 976 edges and the direct tree signaled 160. Compare cumulative cost and retained space as well as callback counts.

Keep the current constructor experimental. A direct implementation needs a plan that exposes its result without exposing schedule positions through `replace` and `value_after`. Before hiding destinations, exclude external readers and names reconstructed by other code. Before specializing child demands, establish their order and independence. A fixed array alone says nothing about the reads inside a leaf callback. Preserve ordinary Loop behavior for observable intermediate destinations. Test a second reader, a reconstructed name and a changing leaf dependency separately.

## Open questions for quadtree construction

[Report 018](https://adapton.github.io/adapton-reports/018/) studies spatial queries. [Report 019](https://adapton.github.io/adapton-reports/019/) studies construction. Keep the following decisions open until we can compare the alternatives.

- **Geometry.** Start with a fixed origin, integer axis-aligned rectangles and disks. Specify boundary ownership, touching, coincident objects, exclusions for self queries and exact distance ties by object ID. Include point and shape intersections and demand for successive nearest neighbors by shortest distance between filled shapes.
- **Naming.** Compare fixed spatial paths with chunk-local partial indexes. Test objects that straddle one or both seams and disks crossing both axes that miss the origin.
- **Canonicality.** Separate agreement on answers from agreement on representation and construction history. Compare fresh construction, ordered reduction and explicit maintenance under insertion, removal, replacement and permutation. Check equal final scenes reached by different histories.
- **Demand and cost.** Include empty buckets that later acquire an object, obsolete readers, changes that preserve the nearest result, and short versus full demand. Measure bucket joins, reads, allocation and retained space before choosing a layout. Keep large performance workloads separate from portable history fixtures.
