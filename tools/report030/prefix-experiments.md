# Why might the native prefix ranking change in Chrome?

Measure the complete session at edit 128. Use the same setup as
[Report 030](https://adapton.github.io/adapton-reports/030/#browser).
Run each command separately in the repository root with the dependencies
from the browser workflows. Substitute 25 for 10 to test the longer prefix.

```sh
opam exec -- python3 -u tools/report030/browser_variants.py 10 --buffer
opam exec -- python3 -u tools/report030/browser_variants.py 10
opam exec -- python3 -u tools/report030/browser_variants.py 10 --matched
opam exec -- python3 -u tools/report030/browser_names.py 10
```

The [first trials](https://github.com/Adapton/adapton-ml/actions/runs/51366163873)
counted 160,349 and 718,379 merged items during Adapton repairs at 10% and 25%.
Incremental with structural cutoffs merged 376,374 and 2,645,975.
These are medians across seeds on both backends. The stream can stop early
but must maintain names, continuations and a tree of published chunks.
The counts exclude output publication, comparisons and other graph work.
Removing the temporary list alone did not reliably improve Chrome time.

* `buffered` keeps the same stream and boundaries with a private array
  per emitted chunk. The driver checks all ranks outside the timer.
* `runs` keeps the filtered input but materializes sorted arrays at joins.
  It publishes one immutable array in one named leaf. This serves the
  same stable prefix query. It gives up the multi-chunk output index.
* `fixed` wires leaf and join thunks when the tree is built. Each leaf
  reads its own cell. A replacement that leaves the filtered result
  unchanged can stop before its parent runs. This relies on a fixed tree
  shape and a fixed demand. Rebuild for structural edits or a new bound.
* `fast` adds a loop that blits the remaining tail once one side empties.
* `peer-fast` gives structural Incremental the identical merge loop as
  `fast`. The [initial wiring trials](https://github.com/Adapton/adapton-ml/actions/runs/51368862582)
  compared against Incremental's original merge. Use `--matched` to
  distinguish the merge implementation from the graph design. The clients
  still differ in leaf filtering, sorting and result publication.
* [Name trials](https://github.com/Adapton/adapton-ml/actions/runs/51366519411)
  use a temporary copy of the library. All clients in that job include
  the same instrumentation. Compare `texts` and `names` to its local
  `adapton` control. They allocate 256 text slots and, for `names`,
  16,384 additional compound slots within the timer. Hits reuse immutable
  symbols after checking the constructor and both operands. This retains
  references and has only been tested for one session per process or page.

SORTWEB gives seed, rotation, backend, method and cumulative microseconds.
Take the median within a seed and then across seeds. For repairs subtract
the first value from the last in each rotation before either median.
Keep independent jobs separate. MERGED gives opening and repair slot counts
for the named seed, backend and method. SYMBOLS gives requests and actual
constructions of text and compound symbols at opening, then during repairs.
The first native Adapton verification also provides the input reference
and therefore appears twice. Neither diagnostic uses the timed runs.
