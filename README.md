# adapton-ml

**Adapton as an OCaml library**: named cells and thunks over ordinary OCaml data, kept in a demanded computation graph
(DCG) and repaired after an edit by change propagation, with the patterns of
[Fumola](https://github.com/Adapton/fumola)'s Adapton primitives. It is a port of
[adapton-rs](https://github.com/Adapton/adapton-rs), with the same engine, the same level trees and the same
demand-driven incremental merge sort, and it logs the same history as Fumola and adapton-rs on the experiments of
[adapton-consensus](https://github.com/Adapton/adapton-consensus) (see [Consensus](#consensus)).

```ocaml
open Adapton

let double c = 2 * get c

let () =
  let c = cell (Symbol.text "input") 21 in
  let t = thunk (Symbol.text "double") double c in
  assert (force t = 42);
  put c 50;
  assert (force t = 100)   (* repaired: the read of `input` was marked when it changed *)
```

| Fumola | adapton-rs | adapton-ml |
|---|---|---|
| `` `name ``, `3`, `s(t)`, `` s-`tag `` | `sym!(name)`, `Symbol::nat(3)`, `s.call(&t)`, `s.tag("tag")` | `Symbol.text "name"`, `Symbol.nat 3`, `Symbol.call s t`, `Symbol.tag s "tag"` |
| `name := value` | `cell(name, value)` | `cell name value` |
| `@c` | `get(&c)` | `get c` |
| `c := value` | `put(&c, value)` | `put c value` |
| `name := thunk { body }` | `thunk(name, f, args)` | `thunk name f arg` |
| `force t` | `force(&t)` | `force t` |
| `force (name := thunk { body })` | `memo(name, f, args)` | `memo name f arg` |
| `do within space s { .. }` | `within_space(&s, \|\| ..)` | `within_space s (fun () -> ..)` |
| `A.peek`, `A.poke`, `A.scratch`, `A.reset` | `peek`, `poke`, `scratch`, `reset` | `peek`, `poke`, `scratch`, `reset` |

## Install

```
opam install adapton
```

The library is `adapton`, and `open Adapton` brings the engine's operations and its modules (`Symbol`, `History`,
`List`, `Level_tree`, `Proj`, `Hash_trie`, ...).

## Semantics

The engine ([`src/adapton.ml`](src/adapton.ml)) is adapton-rs's, which is Fumola's *performance mode*: for each name
the newest node only, a replaced thunk's trace removed with it. A put marks the edges that read what it changed, and
then the edges into their sources (Algorithm 1 of Hammer et al., *Incremental computation with names*, OOPSLA 2015);
a force walks its thunk's trace in order and reruns the thunk only if an input really changed. Allocation edges are
recorded, marked and checked as Nominal Adapton's, and a force ends all clean, as in adapton-rs 0.1.3 and Fumola.

What OCaml changes:

- **Any OCaml data**, compared by `compare`, which stops early at physically equal parts. A value holding a closure
  equals only a value holding the same closure.
- **A thunk is a function and its argument**, `thunk name f arg`, as in adapton-rs. A put compares the thunk it puts
  with the one already under the name, and OCaml closures cannot be compared, so the same thunk means the same
  function, physically, and an equal argument. Top-level functions are allocated once, so they keep a thunk's identity
  across puts. A closure made afresh never matches, so its thunk reruns after every put: correct, but nothing is
  reused.
- **The graph is objects that point at one another**, as Jane Street's Incremental's nodes do: one table (open
  addressing) from names to slots, each slot holding its node and the edges that read it, each edge pointing at its
  target's slot, each trace an array of edges. `scratch` runs its function on a copy of the graph, made in time linear
  in the graph, and puts the original back. (Until 2026-12-13 the graph was persistent maps, so `scratch` was O(1), as
  adapton-rs's im-rc maps make it; then four hash tables, about 2× faster on the hash-trie experiments; the pointers
  and the other changes of 2026-12-14 (Adapton/adapton-ml#4) another 2.3× on the merge sort's first run and 18× on its
  repairs.)
- **Performance mode keeps less than Fumola's**: the top level records no edge (as Incremental's observers do: such
  an edge could never be repaired), and a thunk re-evaluated takes up its old edges again where it reads the same
  names in the same order. Neither changes a result. History mode keeps every edge, as before.

Values are stored without their types (`Obj.t`), as Fumola's are dynamic. Read a name only at the type it was put with.

## Modes, timed spans, and the event log

There are three modes (`Adapton.set_mode`). **Performance** is the default: the engine keeps its six counts (puts,
gets, forces, misses, re-evaluations, reuses) and no history. **Timing** keeps neither, for measuring time alone.
**History** keeps both. `Adapton.timed label f` (or `time_begin` and `time_end`) marks a span. In every mode it reads
the clock around `f` (`Adapton.clock`, which the program sets: `Unix.gettimeofday`, say), and `take_spans ()` returns
the spans ended since its last call, each with its seconds. In history mode a span is also logged, as `timeBegin` and
`timeEnd` events that take no meta-time, the `timeEnd` carrying the engine's six counts within the span.

With `ADAPTON_HISTORY=1` (or `Adapton.set_mode History`) the engine runs Fumola's default
mode, as adapton-rs's does: a replaced thunk's trace stays, every top-level edge and allocation stays, a name used for
two things within one evaluation fails, and `Adapton.history ()` returns every event, node version and edge, with
Fumola's meta-times, node ids `(space, time, meta-time)` and edge ids (from 1001). `History.to_json` writes them in the
JSON of Fumola's `IntoJSON` (`{ "events": [...], "nodes": [...], "edges": [...] }`), values printed structurally, as
OCaml has no types at run time. The same program logs the same history in Fumola, adapton-rs and here, up to how values
and thunk bodies print: [adapton-consensus](https://github.com/Adapton/adapton-consensus) checks it on the standard's
experiments, and `dune test` checks Fumola's own tests' event lists. Counters are pokes in history mode, as Fumola's are.

## The list-tree incremental isomorphism

[`src/list_tree.ml`](src/list_tree.ml) turns a list of named cells into a chunked level tree, and the tree into a list
again, each by a DCG: an edit to the list repairs the tree, and an edit to the tree repairs the list made from it. The
tree's own edits (`remove`, `replace`) find their place by descending from the root, and put exactly the cells that
editing the list and building the tree again from scratch would hold, so a program can edit its input as a tree and
still get back the list it stands for. The test checks both ways of editing against a build from scratch, after every
edit (240 runs, up to 300 elements, K from 0 to 3). It is the merge sort's treeFromList preparation step in the
standard (the experiments `listtree-list` and `listtree-tree`). The merge sort on the list tree (`sorted_stream`,
`sort_tree`: each leaf's chunk sorted, each node's two sides merged lazily) is the standard's sort from version 4 on
(`mergesort-tree` and `mergesort-list`): its edits go to the tree or the list, and neither walks the list.

## Crossover plots

The plots and table below use the [original benchmark](https://github.com/Adapton/adapton-ml/blob/379629292df81f3fa8c90b921b6a9fd0cb2adb87/bench/main.ml).
The current benchmark fills a preallocated array and copies the remaining run with
`Array.blit`. In [Report 013](https://adapton.github.io/adapton-reports/013/#verification),
it won all 48 repeat comparisons at edit 16. All 60 paired DCG histories matched.
Choose OCaml in the [explorer](https://adapton.github.io/adapton-reports/013/#cumulative)
to compare the two versions.

For 32,768 values and 16 edits, full demand took **29.56 ms** with the graph
and **145.45 ms** with repeated OCaml `Array.sort` (4.92×). The first 256 took
5.92 ms. Full demand crossed over at the first edit at all four sizes.

Each point includes the initial demand and all subsequent edits and demands.
The dashed orange line sorts the whole input from scratch each time.
Solid blue lines use the demanded computation graph (DCG). Lines connect
measured medians. The vertical scale varies by panel.

| 4,096 values | 8,192 values |
|---|---|
| ![4,096 values](bench/4096.svg) | ![8,192 values](bench/8192.svg) |
| **16,384 values** | **32,768 values** |
| ![16,384 values](bench/16384.svg) | ![32,768 values](bench/32768.svg) |

The first three result columns give the earliest **measured edit count**
at which the median DCG time beats a full sort and stays ahead at every
later sample. Zero includes the initial build. A dash means no sustained
crossover through edit 16. The last four columns are total milliseconds at edit 16.

| Values | First 256 | First 10% | All | Sort ms | 256 ms | 10% ms | All ms |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 4,096 | 0 | 0 | 1 | 13.10 | 1.54 | 1.56 | 3.64 |
| 8,192 | 0 | 0 | 1 | 28.15 | 1.96 | 2.90 | 7.11 |
| 16,384 | 0 | 0 | 1 | 72.58 | 3.48 | 7.44 | 16.54 |
| 32,768 | 0 | 1 | 1 | 145.45 | 5.92 | 17.59 | 29.56 |

<details>
<summary>Workload, measurements and reproduction</summary>

[The benchmark](bench/main.ml) uses a balanced tree of 256-value blocks.
Each leaf sorts a copy of its block. Thunks merge up to the requested cap.
The baseline concatenates the blocks and sorts a fresh array with `Array.sort Int.compare`.
Only full demand asks both strategies for the same output. This fixed-block
benchmark differs from the level-tree removal experiment in report 92.

Inputs follow the Park–Miller recurrence (multiplier 48271). Edit i, starting
at zero, replaces the first value in block (11 + 37i) modulo the block count
with −i−1. Each checkpoint starts fresh in Timing mode. A major collection
precedes each timed strategy. We retain outputs, then check every result
against the corresponding fresh sort outside the timer. Prepared inputs
and edits are excluded. Wall times use Unix.gettimeofday.

The [runner](bench/run.py) rotates strategy order and shuffles checkpoints,
discards one warm-up round and records seeds 11–15 in [samples.csv](bench/samples.csv).
Measured on a shared Linux Xeon Platinum 8573C with 64-bit OCaml 5.3.0 and
Dune 3.17.2. From the repository root, with Python 3.10 or newer, run

```sh
dune build --profile release bench/main.exe
python3 bench/run.py _build/default/bench/main.exe
python3 bench/plot.py
```

</details>

## The merge sort

[`src/level_tree.ml`](src/level_tree.ml) is adapton-rs's `level_tree`, which is Fumola's `levelTree`, with the same
thunk names, shapes and costs:

- level trees (Pugh and Teitelbaum);
- the input cut into chunks at symbol level K;
- the balanced chunked merge sort, whose merges are lazy (each output chunk's rest is a thunk named by the chunk's
  first symbol);
- the demand (`One`, `All`, `Fraction f`, `Count m`), whose tree stops at a level boundary;
- `chunk_remove`, the edit.

Symbols hash exactly as Fumola's and adapton-rs's do: SipHash-1-3 with zero keys over the printed form, which is what
Rust's `DefaultHasher` computes. So the same input gives the same levels, chunks and trees in all three.
[`src/random.ml`](src/random.ml) makes the same random input.

## Projected gets and forces

A program often reads a cell or forces a thunk only to take one part of what it holds: `E[get c]`, where `E` is a field
`[ ].x`, a component `[ ].1`, an element `[ ].(i)` or a lookup by key. `get_at c p` and `force_at t p` record the
projection `p` on the edge, together with the projected part they saw. When the cell changes, **signaling applies the
projection to the new value and marks the edge only if that part changed**: a more precise, eager cutoff. When a repair
checks a projected force, it compares the projected results.

```ocaml
let px c = 10 * get_at c [ Proj.field 0 ]   (* a point's x *)

let () =
  let c = cell (Symbol.text "p") (1, 2) in
  let t = thunk (Symbol.text "px") px c in
  assert (force t = 10);
  put c (1, 99);                              (* y changed: px's edge is not signaled, so it is not re-run *)
  assert (force t = 10)
```

A projection ([`src/proj.ml`](src/proj.ml)) is data, not a closure, so the same projection can be written down in every
implementation and in the standard. It is a path of steps applied left to right:

- `Field i`: a record field, tuple component or constructor argument, by position, printed `.i`.
- `Index i`: an array element, printed `[i]`.
- `Key k`: in an association list, the value under the first equal key, as an option, printed `{k}`.
- `Pick [p; q]`: several projections at once, their parts as a tuple, printed `(p, q)`.

In history mode, a projected edge's JSON carries `"projection": ".0"`. An edge without a projection writes nothing new,
so every history that uses no projection is as it was. The standard's `typecheck` experiment (version 2 on) uses projected gets.

## Hash tries

[`src/hash_trie.ml`](src/hash_trie.ml) gives finite maps from symbols as Adapton structures whose lookups are
themselves incremental. It is meant for a type checker's or an interpreter's context.

```ocaml
let depth = Hash_trie.depth_for 1000 in
let m0 = Hash_trie.empty ~name:(Symbol.text "ctx") ~depth in
let m1 = Hash_trie.add m0 ~name:(Symbol.text "ctx-x") (Symbol.text "x") 1 in
assert (Hash_trie.find m1 (Symbol.text "x") = Some 1);
assert (Hash_trie.size m1 = 1)
```

### Choosing branch width

`Hash_trie.Wide` offers the same map operations with a layout chosen at construction.

```ocaml
let module W = Hash_trie.Wide in
let m = W.empty ~name:(Symbol.text "env") ~depth:9 ~layout:(W.Fixed 3) in
let m' = W.add m ~name:(Symbol.text "env-x") (Symbol.text "x") 7 in
assert (W.size m' = 1 && W.find m' (Symbol.text "x") = Some 7)
```

`Fixed w` consumes 1–8 bits per branch, clipped at the last digit. Three bits select eight children.
`Program n` chooses a width from the initial program size. `Local keys` chooses it at each prefix from
the number of distinct supplied symbols. Both use the smallest width w with n ≤ 8^w, capped at 6.
The plan remains fixed across edits. Use separate namespaces for separate layouts. Treat published arrays
as immutable. Wider branches shorten paths and copy more slots per write.

The wide map keeps cardinality at the root and leaves. The binary API also offers `Hash_trie.add_root`
for update chains that need only the whole map’s size. Both preserve lookup and size semantics.
Internal counts and DCG histories can change. The default binary API retains its original behavior.
See [Report 017](https://adapton.github.io/adapton-reports/017/#continuum) for the tradeoffs.

### Binary representation

The structure is William Pugh and Tim Teitelbaum's hash trie (["Incremental computation via function
caching"](https://doi.org/10.1145/75277.75305), POPL 1989, pp. 315–328, section 6). Each bit of a key's hash says left
or right, so a trie's shape depends on its keys alone, not on the order they were added in. The Motoko base library's
Trie adapts it ([dfinity/motoko-base, `src/Trie.mo`](https://github.com/dfinity/motoko-base/blob/master/src/Trie.mo);
first `stdlib/trie.as` in dfinity/motoko, 8953b59d4a, 2019-03-07). This one differs from both in three ways, each so
that a small edit to a program makes a small change to its maps:

- **Nodes are cells, and branches hold handles.** A node is a cell named by the map version and its path,
  `ctx-x(/0110)`. A branch holds its children's handles, which are names, not their contents. So a change to a value
  changes one leaf and nothing above it, and a put of equal contents signals nothing. (Thunks would always signal the
  edges that forced them, their new result not yet known.)
- **Every path exists before any lookup follows it.** The empty map is a full tree of the chosen depth, built whole. A
  lookup depends only on the nodes of its own path, root to leaf, through projected gets: from each branch, the child it
  takes; from the leaf, the value under its key. A change elsewhere, even in its own leaf, signals it nothing. Cells are
  read only by gets, never by peeking, which would leave a dependency unrecorded.
- **Sizes are kept in the nodes.** Every node carries its subtree's number of keys, first, as a level tree keeps aux
  data: `size m` is one projected get of the root's count, in constant time, and a reader of the size is signaled only
  when the count changes, not when a value does. A rename can change intermediate counts even when the total is
  unchanged. Writers that read whole branches may then replay. Use `add_root` to avoid publishing intermediate counts.
- **The depth is fixed, and no path is ever shortened.** `depth_for` chooses the depth from the expected number of keys
  and keeps it while the average load per leaf stays between half a key and eight. Trie.mo instead splits a leaf past
  eight keys, which moves keys and renames paths across small edits. Removing and filtering leave every path in place.
  Trie.mo's `filter` rebuilds branches with `combineReducedNodes`, which lifts a leaf into its parent's place, so a
  key's position stops being a function of its hash.

A map is persistent: `add m ~name k v` makes a new version, named `name`, that shares every node of `m` off `k`'s path.
The caller names the versions, say by each binding site's symbol, so that the same version gets the same name when the
program is run again. A key's path is the low `depth` bits of its symbol's SipHash, bit 0 first. Fumola, adapton-rs
and adapton-lean compute the same hash.

The tests include Hazel report 98's statics experiment in miniature: definitions `a_i = i` and `b_i = a_i + b_(i-1)`,
each checked in the context so far. When an edit changes `a_k`'s type, checking with the trie as the context re-checks
`a_k` and `b_k`. Checking with an association list, passed whole, re-checks everything from `a_k` on.

## Hazel report 92's bench

[`bin/report92.ml`](bin/report92.ml) is adapton-rs's `src/bin/report92.rs` (its `demand` and `min` modes). It prints
the same JSON row:

```
dune build
./_build/default/bin/report92.exe demand 50000 12 all 8 0 at:5,777,1500
./_build/default/bin/report92.exe min 50000 12 8 0 at:5,777,1500
```

Each removal runs in scratch from the first run. Each repaired result is checked against a sort from scratch of the
edited input, after the clock stops.

## Consensus

[Standard v7](https://github.com/Adapton/adapton-consensus/pull/43) checks the eight manifest histories,
including two rename cases and a scope edit that changes the target of a use without changing its type.
The [general chunking suite](https://github.com/Adapton/adapton-consensus/blob/main/standard/general-chunking.md)
adds 167 bounded histories and 4,831 demands, including 12 n-ary trie histories. Each output must agree with a fresh checker. The suite compares
normalized graph histories including edge status. Timing and crossover positions are experimental results.

CI's `consensus` job checks this library against the **standard**: what the members of
[adapton-consensus](https://github.com/Adapton/adapton-consensus) agreed on for its experiments, where no implementation
is canonical. From version 3 the standard has three parts, all read from one history: the history itself (every event,
node version and edge), where each timed span begins and ends, and the engine's six counts within each span.

adapton-ml is one of the three **core** members, with adapton-rs and adapton-lean: a new version is adopted
when all three reproduce it. Fumola and the newer ports are secondary members, which follow when they can.

A change here that alters the history fails the job, which names the first differing item. A new semantics is proposed
there, as a pull request updating the standard, named in this repository's `consensus-ref` file (normally `main`) while
the core members follow it. See its [WORKFLOW.md](https://github.com/Adapton/adapton-consensus/blob/main/WORKFLOW.md).

[`tools/agree.py`](tools/agree.py) still compares report 92's bench here with adapton-rs's, count for count, by hand:

```
python3 tools/agree.py --rust ../adapton-rs/target/release/report92 [--history]
```

It prints timings beside the counts, for interest only. For measurements of this library beside adapton-rs, see
[Hazel report 96](https://matthewhammer.org/hazel/reports/096/).

## Tests

`dune test` runs:

- adapton-rs's engine tests, ported;
- the symbol hashes against Rust's;
- the random input against Fumola's;
- the merge sort, with every repair checked against a sort from scratch after removals kept one after another;
- adapton-rs's ticket 1048 regression (a merge's rest thunk whose name moved to another allocator);
- 300 small inputs, each with removals in a random order.

With the allocation edges' marking turned off, three of these fail.

## License

Apache-2.0, as Fumola and adapton-rs.

## Work toward v8

[Loop.reduce and open quadtree questions](V8.md) describes the OCaml prototype and the decisions still needed for consensus.
