## 0.4.1 (2026-12-29)

- Verify [Adapton standard v10](https://github.com/Adapton/adapton-consensus/blob/v10/standard/release-v10.md) in CI. The new type-checking experiment checks answers, graph histories and span counters across OCaml, Rust and Lean 4.
- Add the [binding-view benchmark](https://github.com/Adapton/adapton-consensus/tree/v10/experiments/binding-views) and its crossover and repair speedup plots to the README. Fresh checks every definition in order. Adapton reuses the same checker in chunks.
- The engine, public API and history format are unchanged from 0.4.0.

## 0.4.0 (2026-12-27)

- Support [Adapton standard v9](https://github.com/Adapton/adapton-consensus/blob/main/standard/release-v9.md). Use `Standing.group`, `observe`, `value`, `stabilize` and `release` to keep ordinary roots current across batches of edits.
- Ordinary forces continue to work before stabilization and after release. The v8 history format, repair counters and settled checkpoints are unchanged.
- Include experimental support for fixed regions and direct readers. These extensions are specific to OCaml.

## 0.3.2 (2026-12-24)

- After a single removal in merge sort, reuse unchanged value and symbol pairs in a freshly sorted leaf. Other thunk results and engine equality are unchanged.

## 0.3.0

This release targets [Adapton standard v8](https://github.com/Adapton/adapton-consensus/blob/v8/standard/release-v8.md).
The changes below build on the 0.2.0 work described next. For users upgrading from opam 0.1.0, both sections apply.

- Count edge signals, edge alignments, aligned repairs and repair checks without recording a history. Update code that constructs statistics records to supply the new fields. Timing events retain the original six counters.
- Capture optional settled checkpoints after a demand in history mode to compare stored values across repairs.
- Choose an n-ary hash trie and reuse bounded path symbols and branch projections. Regression tests cover repeated edits to a single leaf.

## 0.2.0 (2026-12-15)

The library now reproduces version 4 of the Adapton standard
([adapton-consensus](https://github.com/Adapton/adapton-consensus)); 0.1.0 reproduced version 1.

### Added

- **Projected gets and forces** (`Proj`, `get_at`, `force_at`): an edge depends on a part of a value, and is
  signaled only when that part changes (#3).
- **Hash tries** (`Hash_trie`): maps from symbols whose lookups are incremental; a lookup depends on its own path (#3).
- **Loops** (`Loop`): a sequence of steps as a level tree of thunks, passing a value from step to step by
  destination; a change to one step is repaired along its path (#3).
- **The list tree** (`List_tree`): a list of named cells becomes a chunked level tree by a DCG, and the tree a list
  again; tree edits (`remove`, `replace`) that agree with editing the list and building the tree again; and the merge
  sort on it (`sorted_stream`, `sort_tree`), whose edits walk no list (#5).
- **Timed spans** (`time_begin`, `time_end`, `timed`, `take_spans`, on the clock `clock`): a span's seconds in every
  mode; in history mode, `timeBegin` and `timeEnd` events, the latter with the engine's six counts within the span
  (puts, gets, forces, misses, re-evaluations, reuses) (#5).
- **Three modes** (`set_mode`): `Timing` (no counts, no history), `Performance` (counts; the default) and `History`
  (#5).
- `thunk_at`: a thunk's handle by name (#5).

### Changed

- **The engine keeps its graph by pointer** (#4): a slot per name in one open-addressing table, mutable engine state,
  a re-run thunk's old edges taken up again, a hash that allocates nothing. Histories are unchanged, item for item.
- **No edge is recorded at the top level** in performance mode (#4): a `get` or `force` outside any thunk reads
  without leaving an edge.
- **The merge sort's chunk merge and leaf sort are faster** (#6): first runs take 0.64 of the time before and repairs
  0.81, in one run with both builds on one machine; the engine's counts are the same.
- `mode` has a third constructor, `Timing`: a match on it needs the new case.
- Internal names removed from `Engine`: `alloc_of`, `readers_of`, `thunk_node`.

### Fixed

- **A removed edge kept alive the value it had seen** (#7): after #4, an edge removed from the graph stayed in its
  target's readers until they were compacted, and held a get's value, a force's result or a put's node with it, so
  the live heap grew with every edit (921,000 words over 60 edits of a 30,000-element sort; 25,000 with the fix).

## 0.1.0 (2026-12-13)

The first release: named cells and thunks, the demanded computation graph and change propagation, level trees, the
chunked demand-driven merge sort, performance and history modes.
