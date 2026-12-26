# Moving reversals in a forest

This is a research workload for [Report 035](https://adapton.github.io/adapton-reports/035/#forest).
Each slot contains four site IDs in root-to-tail order. Add each site's
weight to the predecessor's result. Demand the sum of all results modulo
2^28. The reverse oracle weights each input by its number of uses.
A reversal changes four predecessor links. A tail exchange changes two.
The caller supplies one or two replacement slots and asks once per edit.
An edit never replaces the whole input.

## Reproduce

Use the release build and dependencies in
[the workflow](../../.github/workflows/forest.yml). The driver uses
`tools/report030` for the native clock, Chrome harness and CDP heap probe.
With Playwright installed in the Python environment and google-chrome on PATH, run

```sh
for n in 10000 50000 100000 1000000; do
  for workload in root tree linked sites segments; do
    opam exec -- python3 -u tools/forest/run.py "$n" "$workload"
  done
done
```

Each invocation builds both binaries and writes JSONL traces to the working
directory. The default workflow runs root. The other schedules can be
repeated with the same command. Use an empty working directory for each
run if retaining previous traces and the small history export.

- **linked** reverses one path, exchanges tails with a second, then reverses
  the second path. Repeat with 20 sampled pairs, then undo all 60 edits.
- **sites** alternates randomly located reversals and exchanges, then undoes
  them. At first touch both schedules materialize the old path before the
  edit for graph clients. A moved site keeps its identity. No eviction.
- **segments** uses the sites schedule with balanced contiguous runs in
  place of individual sites. Only run heads can change predecessors.
  The full graph is paid for at opening. Width 1 is included at 10k.
  Other target widths are 256 and 4096, with rounding to complete paths.

## Read the results

The generator allocates inputs and prepares changes outside the clock.
Each timing uses a new process or page. The seeds are 17, 42 and 73.
There are three rotations per seed. The check pass compares each scalar to
the oracle and verifies exact undo. The heap pass retains the editor and
reports bytes after full collection, subtracting the input baseline.
The small history at 10k is a separate 32-site witness.

The `FOREST` records contain runtime, sites, width (0 for sparse), client,
cumulative microseconds at opening and edits 1, 4, 12, 48, 120, total repair
microseconds, additional heap bytes at open and end, sustained lead and
per-seed leads over Fresh, then signals, checks, reevaluations, Incremental
nodes created and recomputed after opening. Use medians within seed and then
across seeds. Fresh cannot beat itself. A null lead means no sustained lead.
A numeric `DUAL` outcome is the edit where independent binds raised a cycle
exception. Other errors fail the run.

For individual sites, scan is Fresh, plain is a map updated in OCaml,
named uses Adapton site thunks, and fused uses one Adapton thunk per
touched slot. Incremental alternatives are whole (snapshot), patch
(stateful map updated once per stabilization), local (one map per touched
slot), unroll (three layers over base weights), and cut (disconnect and
stabilize before linking). The patch client requires every change to be
delivered in order. The staged client hides the intermediate value.
These shortcuts rely on explicit path boundaries and a scalar demand.
No conclusion about arbitrary forests or a formal lower bound follows.

## Stable root follow-up

The tree schedule uses the identical linked edits on individual sites.
Test a cut every 128 path slots against symbol levels 1, 3 and 5. Each
replacement copies one or two leaf arrays and the spines leading to them.
The Adapton tree puts this persistent forest into one input cell and
forces one stable sum, memoizing each child by binary position. The
Incremental split client builds the same tree, updates only changed
leaves and stabilizes. Both compute short paths inside a leaf, so this
is a second solution to the same demand, not a test of individual binds.
The TREE records use the FOREST schema with level in the width field.

## Constant-time submission

Run the root schedule with the same size argument. It uses linked edits,
K3 and the original scan, tree, split and patch controls. Deferred and
Indexed both submit one immutable command containing an epoch, the last
snapshot handle and at most two replacement slots. The epoch changes on
every edit, including undo. Demand one stable root before the next edit.
The driver retains the snapshot returned alongside the requested sum.
All path copying happens inside the demand and counts toward elapsed time.
Deferred copies affected leaf arrays. Indexed keeps per-leaf replacements
in a persistent map and adjusts that leaf's sum. Restoration drops a map
entry when the original path returns. Both use memoized subtree sums.
These are specialized clients for explicit slot edits and an additive
answer. They do not expose per-site dependency reversals to the engine.
