# Tabled reachability on a layered DAG

This candidate for [Report 034](https://adapton.github.io/adapton-reports/034/#proofs)
implements one finite positive Datalog program in OCaml. It specializes
the relation to three disjoint partitions with two overlapping goals.

```
reach(X,G) :- edge(X,G), terminal(G).
reach(X,G) :- edge(X,Y), reach(Y,G).
answer(Q,X) :- member(Q,G), reach(X,G).
member(a,left). member(a,common). member(b,right). member(b,common).
```

The table for G contains every X with a path to G, once even if several
proofs exist. A terminal has no outgoing edge. A query returns its private
table plus the shared one. A pair retains the requested order and goal IDs.
A table is a bitmap over stable source IDs, so producing all answers requires
no enumeration after demand. An edit never shifts the IDs. This is specialized
bottom-up tabling, not a general interpreter or cyclic deletion algorithm.

## Workload card

Use equal numbers of 64-row groups per partition. Every group has its own
vertices and edges to earlier rows only, plus one edge from row zero to its
partition terminal. A first path through row one and a redundant second edge
at row two make the two deletion cases deterministic. The generator randomizes
the remaining two outgoing slots. Missing slots encode absent facts.
The common prepared input contains only the adjacency columns, dimensions
and edit schedule. Charge the construction of all incremental indexes,
symbol cuts, graph nodes and first demand. Fresh evaluates the recurrence
by a linear pass per required partition, computing the common table once
per request and retaining no result from earlier requests.

* Switch starts at a, switches to b, then returns to a.
* Hidden starts at a, removes a right gate, switches to b, switches back
  to a and restores the gate. A later switch must see the restored value.
* Share asks for (a,b). Remove the common gate of one group, then restore
  that same fact. The next pair removes and restores a redundant edge.
* Swap asks for (a,b), then (b,a), then (a,b). No reachability fact changes.

One indexed edit, then one complete demand at each step. All groups in
one chunk use the same immutable columns and one optional omission. Each
trace has at most one missing editable fact at once. Select groups with
a seeded PRNG. Split before a group whose local numeric symbol reaches K.
Use the same cuts for inputs, leaf tables and output leaves, with balanced
binary joins. The rule has no intermediate stream. K applies to group IDs.
Report actual lengths in vertices. The unit of scale is source vertices,
excluding three sink constants. This workload tests reuse of dormant
tables, common dependencies and changes of order. Static topology and
the known goal universe favor preconstruction. Swapping is a control.

## Replay

Run from the repository root with OCaml 5.4.1, dune, Incremental v0.17.0,
js_of_ocaml 6.4.1, mtime 2.2.0, Google Chrome and Python Playwright 1.55.0.

    opam exec -- python3 tools/datalog/run.py switch 521 3 5 7
    opam exec -- python3 tools/datalog/run.py hidden 5209 5

Use switch, hidden, share or swap. Arguments are groups per partition
and the K levels to run. Sizes are 100,032 and 1,000,128 vertices. Seeds
17, 42 and 73 drive a 24-bit linear congruential generator. Each ordinary
successor exists with probability 4/5, the alternate with probability 3/4.
The first two rows after a gate override those probabilities. Duplicates
would count once. Check sessions compare every bit by reverse traversal
and the input and edit fingerprint across clients. A small Adapton history
smoke check compares event and edge record counts across builds. This is
not a normalized standards conformance check.

Select uses Incremental.if_ for a single goal. Keep combines both and selects
the result, paying to keep hidden work current. Both pair workloads require
both goals, so only one Incremental implementation is measured there.
Adapton installs all thunks, then forces just the requested goals. The
clients share the same evaluator. Output chunks are immutable once built.
Both maintained versions stop propagation for an equal leaf bitmap.
Fresh writes contiguous bitmaps instead of building a persistent join tree.

Each timing uses a fresh process or page. Rotate each client through each
position per seed. RESULT gives case, vertex count, K, runtime, method,
cumulative microseconds at edits 0/1/4/12/48/120, repair microseconds,
total retained bytes at baseline/open/end, sustained crossover vs Fresh
and per-seed crossings. Take medians within seeds then across seeds.
Repairs subtract opening within each run. Space runs are separate.
WORK gives median, p95 and max over all edits for leaf evaluations, rows
scanned, joins, signals, checks, misses, reevaluations, Incremental
recomputations, nodes becoming necessary and nodes becoming unnecessary.
The same JSONL contains every cumulative timestamp and counter delta.
