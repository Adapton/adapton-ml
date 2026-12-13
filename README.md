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
`List`, `Level_tree`, ...).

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
- **The graph is persistent maps** (`Map`, `Set`) in one reference, so `scratch` saves and restores it in O(1), as
  adapton-rs's im-rc maps do.

Values are stored without their types (`Obj.t`), as Fumola's are dynamic. Read a name only at the type it was put with.

## History mode and the event log

Performance mode is the default. With `ADAPTON_HISTORY=1` (or `Adapton.set_mode History`) the engine runs Fumola's default
mode, as adapton-rs's does: a replaced thunk's trace stays, every top-level edge and allocation stays, a name used for
two things within one evaluation fails, and `Adapton.history ()` returns every event, node version and edge, with
Fumola's meta-times, node ids `(space, time, meta-time)` and edge ids (from 1001). `History.to_json` writes them in the
JSON of Fumola's `IntoJSON` (`{ "events": [...], "nodes": [...], "edges": [...] }`), values printed structurally, as
OCaml has no types at run time. The same program logs the same history in Fumola, adapton-rs and here, up to how values
and thunk bodies print: [adapton-consensus](https://github.com/Adapton/adapton-consensus) checks it on report 92's merge
sort, and `dune test` checks Fumola's own tests' event lists. Counters are pokes in history mode, as Fumola's are.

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

CI's `consensus` job checks this library against the **standard**: the history that Fumola, adapton-rs and adapton-ml
agreed on for the experiments in [adapton-consensus](https://github.com/Adapton/adapton-consensus), where no
implementation is canonical. A change that alters the history fails the job, which names the first differing item; a
new semantics is proposed there, as a pull request updating the standard, named in this repository's `consensus-ref`
file (normally `main`) while the three implementations follow it. See its
[WORKFLOW.md](https://github.com/Adapton/adapton-consensus/blob/main/WORKFLOW.md).

[`tools/agree.py`](tools/agree.py) still compares report 92's bench here with adapton-rs's, count for count, by hand:

```
python3 tools/agree.py --rust ../adapton-rs/target/release/report92 [--history]
```

It printed timings beside the counts, for interest only. On one laptop, one run each, OCaml 5.2 without flambda ran
about 1.5 to 3 times slower than Rust, both first runs and repairs.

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
