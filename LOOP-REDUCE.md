# Ordered reduction with Reduction.make

This experimental OCaml module builds a tree of ordinary thunks. The public plan type is abstract. The v8 standard covers counters and checkpoints. The reduction schedule and spatial design questions below remain local experiments.

[Report 019](https://adapton.github.io/adapton-reports/019/#build-results) builds an index from chunks of rectangles. A sequential accumulator makes a front edit change every later prefix. A balanced reduction makes each partial index depend only on its own chunk. Only ancestors of changed results need to merge again.

```ocaml
open Adapton

let sum inputs =
  Reduction.make ~name:(Symbol.text "sum") ~empty:0
    ~leaf:get ~combine:( + ) inputs

let () =
  let x = cell (Symbol.text "x") 4 in
  let y = cell (Symbol.text "y") 7 in
  let plan = sum [|Symbol.nat 0, x; Symbol.nat 1, y|] in
  assert (Reduction.run plan = 11);
  put x 8;
  assert (Reduction.run plan = 15)
```

Choose the abstraction by the input and the dependencies.

| Operation | Input | What one step reads |
| --- | --- | --- |
| `Loop.make` | An ordered sequence | The previous destination when the step needs it |
| `Reduction.make` | Fixed, distinctly named chunks | A chunk's own inputs, or two child results |
| `Level_tree.reduce_up` | An existing level tree | Both children at a memoized branch. An immediate leaf has no separate thunk |

In the two-leaf test, changing the left input invokes one leaf callback in `Reduction.make` and two in `reduce_up`. Both give the same answer. A leaf can read any cells it needs. The engine tracks those reads even if the set changes after an edit.

## Names, order and invalidation

Use a distinct plan name in the current space. Each input symbol must be unique within the plan. Duplicate symbols fail before installing any thunk. Reserve the names under the plan’s `leaf` and `join` tags. The abstract interface hides handles but cannot prevent clients from reconstructing names. Do not rebind them.

For n positive inputs the plan installs n leaf thunks and n − 1 join thunks. A join is named by the first symbol on its right. Each nonempty range splits at its floor midpoint. Demand forces the left child before the right, so an associative operation need not commute. A singleton calls only the leaf. Empty input returns the supplied empty result.

Build once and edit cells read by the callbacks. The plan keeps only its root handle for nonempty inputs. Each reader of `Reduction.run` observes that root. A change to one independent leaf can rerun at most ⌈log₂ n⌉ joins if the combines have no other changing inputs. An unchanged partial result can stop reevaluation earlier. This bound excludes work inside callbacks, equality checks and signal propagation.

## Comparison

[Report 33](https://adapton.github.io/adapton-reports/033/) asks when private storage and fixed connections are legal. The old Loop prototype built a second scheduling tree with per-step destination cells. The new interface exposes only the answer. It uses ordinary name resolution and repair, allowing multiple readers and changing leaf dependencies. Existing `Loop.make` clients keep their intermediate destinations.

Run `python3 tools/report030/loop_reductions.py 512 1 | tee scope.log` with the dependencies in [the workflow](.github/workflows/loop_reductions.yml), then `python3 tools/report030/loop_reductions.py summary < scope.log`. Each job uses 16 rows of weighted sums, 128 batches, three seeds and rotating execution order. Every eighth batch changes the quantized inputs. A separate check compares the complete workload and answer traces across methods and runtimes against a fresh sum.

Compare the previous schedule (`loop`), public API (`reduction`), hand-wired ordinary thunks with numeric names (`direct`), midpoint level tree (`up`), specialized Fixed tree (`tree`), flat Settled and Indexed controls and both Incremental layouts. The flat controls assume all children are independent and always demanded. Generalize only after testing expensive joins.

Timing includes graph construction and every edit and demand. Space runs separately in fresh processes or pages. Take the live heap after full collection before graph construction, after opening and after batch 128. Keep the workload, editor, demand function and latest answers alive. Report total post-collection heap at batch 128 in decimal MB, including runtime and workload. Keep the baseline as a diagnostic only. V8 can reclaim startup data after this first sample, making subtraction misleading. Chrome measures V8 used heap, native OCaml measures live words scaled by word size. Compare within each runtime. Neither measure gives allocation traffic or peak memory.

## Open questions for quadtree construction

[Report 018](https://adapton.github.io/adapton-reports/018/) studies spatial queries. [Report 019](https://adapton.github.io/adapton-reports/019/) studies construction. Keep the following decisions open until we can compare the alternatives.

- **Geometry.** Start with a fixed origin, integer axis-aligned rectangles and disks. Specify boundary ownership, touching, coincident objects, exclusions for self queries and exact distance ties by object ID. Include point and shape intersections and demand for successive nearest neighbors by shortest distance between filled shapes.
- **Naming.** Compare fixed spatial paths with chunk-local partial indexes. Test objects that straddle one or both seams and disks crossing both axes that miss the origin.
- **Canonicality.** Separate agreement on answers from agreement on representation and construction history. Compare fresh construction, ordered reduction and explicit maintenance under insertion, removal, replacement and permutation. Check equal final scenes reached by different histories.
- **Demand and cost.** Include empty buckets that later acquire an object, obsolete readers, changes that preserve the nearest result, and short versus full demand. Measure bucket joins, reads, allocation and retained space before choosing a layout. Keep large performance workloads separate from portable history fixtures.
