# adapton-ml

[Run the type checker and explore the experiment drivers](EXAMPLES.md)

Adapton is an OCaml library for incremental computation. Give a computation a name, change an input, then ask for the answer again. Adapton tracks what each computation read so it can reuse work that still holds.

**[Watch one edit](https://adapton.github.io/adapton-reports/023/#quickhull-movie)** · **[Explore crossover data](https://adapton.github.io/adapton-reports/012/#cumulative)** · **[OCaml in the browser](https://adapton.github.io/adapton-reports/028/#results)** · **[All reports](https://adapton.github.io/adapton-reports/)**

## When does the graph pay for itself?

Building the graph takes time. The crossover is the edit where the cumulative cost of building and repairing it falls below the cost of computing fresh answers. Start at edit zero to see the initial cost, then change how much output the client requests.

In [Report 027’s first-chunk experiment](https://adapton.github.io/adapton-reports/027/#first), the specialized sort reached a sustained lead at **edit 1 in OCaml** with K10, 100,000 items and 128 distinct key replacements. The client requested only the first sorted chunk. Try the [full-demand replay](https://adapton.github.io/adapton-reports/029/#run-sort100) to see how much more work the graph can contain.

| Question | Explore |
|---|---|
| How does demand affect sorting? | [Select OCaml and vary demand](https://adapton.github.io/adapton-reports/012/#cumulative) · [Watch two merge streams rejoin](https://adapton.github.io/adapton-reports/025/#merge) |
| How far does a rename propagate? | [Compare type-checking costs](https://adapton.github.io/adapton-reports/011/#cumulative) · [Follow a binding through the graph](https://adapton.github.io/adapton-reports/026/#movie) |
| What happens when a hull point disappears? | [Remove and restore a pivot](https://adapton.github.io/adapton-reports/029/#run-disk) · [Step through repair](https://adapton.github.io/adapton-reports/023/#quickhull-movie) |
| Which other examples are ready to try? | [Benchmark dashboard](https://adapton.github.io/adapton-reports/022/#inventory) · [DCG collection](https://adapton.github.io/adapton-reports/029/#explore) · [Annotated OCaml listings](https://adapton.github.io/adapton-reports/029/#appendix) |

The animations illustrate dependencies in recorded examples. Use the timing plots for measurements of a particular implementation.

## How far does a type change travel?

In this [toy type checker](https://github.com/Adapton/adapton-consensus/tree/b9ef46865fb046cac368aec48fb1efb7d947e764/experiments/binding-views), changing an integer to a float creates three errors. A later definition shadows that name, and the visible types agree again. Both engines return the program’s error count, the final binding of `x` and the watched result.

**Fresh** starts from an empty environment on every demand. It loops over the flat array of definitions, resolves `x`, `y` and `z` in a three-entry array and recursively checks each expression, including both branches of a conditional. It uses no chunk tree, hash trie or previous typing results. The shared executable selects Adapton timing mode before measurement. The timed Fresh path makes no Adapton calls.

**Adapton** uses the same recursive checker and three-entry environment. It pays for a tree of chunks at edit zero. Each edit updates one slot, signals its chunk and forces the same root.

![OCaml cumulative costs over the first 16 edits at 131,072 definitions](docs/binding-views/crossover.png)

At 131,072 definitions, the graph took **13.18 ms** to build and answer, compared with **2.07 ms** for Fresh. The measured cumulative lead held from **edit 6**. Including startup, the speedup over 512 edits was **63.88×**.

![OCaml repair speedup relative to Fresh from 32 through 131,072 definitions](docs/binding-views/speedup.png)

The second plot excludes startup. At 128 definitions the median ratio was 0.87×, favoring Fresh. At 131,072 it reached 330.46×. These are six paired runs per size at K = 6 on one machine, with three names and local type changes. A longer dependency chain can change the result.

[Reproduce the benchmark](https://github.com/Adapton/adapton-consensus/tree/b9ef46865fb046cac368aec48fb1efb7d947e764/experiments/binding-views#measurement-and-replay) · [All sizes](https://github.com/Adapton/adapton-consensus/blob/b9ef46865fb046cac368aec48fb1efb7d947e764/experiments/binding-views/results.md) · [Chunk-size sweep](https://github.com/Adapton/adapton-consensus/blob/b9ef46865fb046cac368aec48fb1efb7d947e764/experiments/binding-views/tuning.md) · [Consensus proposal](https://github.com/Adapton/adapton-consensus/pull/60)

## Try two edits

Adapton-ML 0.4.0 implements [Adapton standard v9](https://github.com/Adapton/adapton-consensus/blob/main/standard/release-v9.md). The opam package is [`adapton`](https://opam.ocaml.org/packages/adapton/). With OCaml 4.14 or later, run `opam update` and `opam install adapton.0.4.0`. If your index does not list it yet, use `opam pin add adapton.0.4.0 git+https://github.com/Adapton/adapton-ml.git#v0.4.0`.

Save the example as `main.ml` and add `(executable (name main) (libraries adapton))` to `dune`. Run `dune exec ./main.exe`.

```ocaml
open Adapton

let parity x = get x mod 2
let answer p = 40 + force p

let () =
  let x = cell (Symbol.text "input") 2 in
  let p = thunk (Symbol.text "parity") parity x in
  let result = thunk (Symbol.text "answer") answer p in
  assert (force result = 40);
  put x 4;
  assert (force result = 40);
  put x 5;
  assert (force result = 41)
```

Bind each thunk body once and pass its inputs explicitly. The engine compares the function identity and argument when you publish a thunk under an existing name. Keep published values immutable and use `put` to change a cell.

The first force records a **demanded computation graph** (DCG). The answer forces the parity thunk, which reads the input cell. Changing 2 to 4 signals both dependencies. On the next force, parity runs again and still returns zero, so the answer can reuse 40. Changing 4 to 5 changes parity and the answer must run again.

## Keep an answer current with Standing Demand

An editor can register a thunk once and refresh it after each batch of edits. Another client can still force the same thunk at any time. This example uses the ordinary engine API and the [v9 observer contract](https://github.com/Adapton/adapton-consensus/blob/main/standard/standing-v9.md).

```ocaml
open Adapton

let double x = 2 * get x

let () =
  let x = cell (Symbol.text "quantity") 2 in
  let total = thunk (Symbol.text "total") double x in
  let group = Standing.group () in
  let view = Standing.observe group total in
  assert (Standing.value view = 4);
  put x 3;
  put x 5;
  Standing.stabilize group;
  assert (Standing.value view = 10);
  Standing.release view;
  put x 6;
  assert (force total = 12)
```

Observation forces the root immediately. Stabilization visits live registrations in order, including duplicates. Reading a live handle also forces its root, even before stabilization. Release removes just that registration. The fixed-region and direct-reader APIs in [Standing](src/standing.mli) are experimental OCaml extensions.

## Measure or inspect a repair

Select the mode before building the graph. Changing modes resets the engine.

| OCaml call | Purpose |
|---|---|
| `set_mode Timing` | Measure elapsed time alone |
| `set_mode Performance` | Read ten cumulative counters with `count_vector_v8 ()` |
| `set_mode History` | Keep the graph history and counters |

After `force result` returns, call `checkpoint result` in history mode. Export with `History.to_json (history ())`. Capture once after each demand to compare with the previous result for that root. The 2-to-4 edit gives parity a new version with the same stored value.

For counts, take snapshots before the edit, after the edit and after the next demand. Subtract adjacent snapshots to separate signaling from repair. See [the ten counters](https://github.com/Adapton/adapton-consensus/blob/main/standard/counts-v8.md) and [checkpoint format](https://github.com/Adapton/adapton-consensus/blob/main/standard/settled-v8.md).

## Combine independent chunks

[Reduction.make](LOOP-REDUCE.md) builds a balanced reduction over fixed, named inputs. The example shows how to edit one cell and demand the sum again.

## Develop and reproduce

Run `dune test` in this checkout. OCaml is one of three Core implementations of the [Adapton standard](https://github.com/Adapton/adapton-consensus). Shared tests compare outputs and normalized histories across Rust, OCaml and Lean.

[Hash tries](src/hash_trie.ml) · [Level trees](src/level_tree.ml) · [Projected reads](src/proj.ml) · [Engine](src/engine.ml)

[Implementation guide and historical benchmark commands](GUIDE.md) · [Adapton project](https://adapton.org/) · [Apache 2.0](LICENSE)
