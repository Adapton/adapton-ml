# QuickHull · direct demand and readback

Use OCaml 5.2 from the port root.

```sh
opam install dune incremental.v0.17.0 mtime.2.2.0
opam exec -- dune build --profile report030 tools/report030/quickhull/hull.exe
python3 tools/report030/quickhull/run.py
```

The client comes from the runnable Report 022 isolated-pivot benchmark (adapton-reports 991c4a58, reports/022/polish/hull.py time). The input partition now accepts a slot initializer. The original QuickHull generator, fresh recursion, geometric operations, isolated Adapton stream and ordered independent oracle are retained. Incremental shares the candidate tree, winners, partition and split logic. Its adapter uses bind per pivot with a watched omission per block and a tree of results. Adapton suspends the stream at symbol boundaries. The comparison includes this difference in graph representation.

Use K7, Gaussian and uniform disk inputs, and the original pivot schedule. The target driver replaces alternate removal and restoration pairs with the clockwise successor of the protected left endpoint. The first removal uses that successor and the next edit restores it. These are indexed edits prepared outside the timer. Every answer includes the full closed hull. Ordinary demands its root. Readback also publishes the successor and independently reads the stored ID in the same demand. The Adapton wrapper reads through a named cell. Incremental either orders the read by an explicit dependency on the publisher and uses latest_value, or stabilizes twice with a watch. A single stabilization with a watch is a correctness control only.

Each check traverses every answer against an integer monotone chain. QCHECK records n, distribution, schedule, seed, changes of successor and stale watch reads including the initial empty read. QTIME records the same first four fields, rotation, client and cumulative nanoseconds. Setup includes building the method's state and the initial demand. Geometry and partition work inside that demand is timed. Static coordinates, names, edit selection, oracle preparation and printing are outside. No runtime history or counters. Seven rotations per seed give each client each starting position. Compare only curves with the same demand and edit schedule.
