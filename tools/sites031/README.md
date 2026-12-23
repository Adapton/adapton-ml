# Copy propagation at larger sizes

The runnable solver and driver come from [Report 022](https://github.com/Adapton/adapton-reports/tree/f91c01714e45650c156d81d9d19365bd209544ee/reports/022/sites). The current engine supplies signal counts directly. Use OCaml 5.3 on a 64-bit host. In this directory run `PORT=../../src bash build.sh` then `python3 scale.py tail`. Use a large stack as in the workflow.

Starting with an allocation every sixteenth variable, delete one distinct copy, demand all site sets, then delete the next copy without restoring the first. Continue for 32 deletions. Keep K6, global Fresh and the separate traversal oracle. The head and tail of a chain expose different downstream regions. A shortcut can disappear without changing a fact. Small rings and one large ring test how much the original cycle confines the solver. This is the copy subset of points-to analysis. There are no loads, stores or insertions.

Each SITES record gives shape, size, seed, count rows and cumulative CPU microsecond traces (0 Fresh, 6 Adapton). Count columns give diagnostic time, signals, reevaluations, misses, reads, forces, vertices solved, changed site memberships, blocks, longest block and edge endpoints. RESULT gives median session times over seeds after taking each seed's median of seven runs, their ratio, median total vertices solved and median total membership changes after opening.

## Repartition after opening one ring

After the same build, run `python3 split.py` with the workflow's stack
settings. This compares Fresh, fixed K6 and a one-time K6 rebuild. The
first deletion u → v turns the ring into a path ending at u. Number its
vertices u, u−1, … modulo n, so every remaining dependency goes to a
larger index. Rebuild the graph and Adapton state in that order and keep
the new blocks for all later deletions. Allocation bits retain their
original identities. Only the ring driver uses this rule. It assumes
deletions only and does not discover SCCs in an arbitrary graph.

Each WORK line gives size, seed, variant, blocks after the first edit and
vertices solved over all 32 edits. Each TRACE line gives size, seed,
variant and cumulative CPU microseconds at opening and after each edit
(medians of seven runs). Time includes opening, graph rotation, engine
reset, repartitioning and demand of the full result tree. As in scale.py,
materializing a flat array for comparison is outside timing. For split,
this also converts tree positions back to original variable order.
Each variant is checked independently against allocation reachability
at all 33 demands. The checks also compare edit order and changes in
site membership.

CROSS gives the first demand from which split stays strictly ahead of
the named baseline through edit 32 (0 means opening, 33 means never).
SESSION gives the median over seeds of the final cumulative CPU times
in Fresh, fixed, split order.

## Splitting SCCs after arbitrary copy deletions

Run `python3 scc.py` after building as above. To select a size and
workloads, run e.g. `python3 scc.py 32768 ladder mixed ring`. Use sizes
divisible by 64 and at least 256. Use the same stack settings as scale.py.
The optional final driver argument `scc` selects this strategy. It uses
one Adapton thunk per strongly connected component, independent of K6.

Each SCC shares a site set. Start with Tarjan on the complete dependency
graph. Deleting an edge between SCCs changes only the receiving component's
incoming copies. Deleting an internal edge can only split its old SCC.
Rerun Tarjan on that induced subgraph, ignoring all deletions to date.
If the SCC stays intact, every member is still reachable from every other
member, so the existing result and incoming dependencies remain valid.

Name each component by its minimum vertex. One child retains the old name.
Use reverse edges to find consumers of moved vertices and republish their
incoming component IDs, even when the site sets happen to be equal.
The driver maintains the mutable partition. Thunks see immutable member
lists and predecessor IDs. A balanced tree demands groups of up to 64
component IDs, with membership lists and one site set per component.
As with K6, the timer charges construction, edits and demand of the full
tree. Expanding it to one row per variable is outside timing. There is
no engine reset between edits. Insertions and SCC merges are out of scope.

The ladder has 64 interleaved rings connected in both directions along
a path. Each deletion removes one reverse link. The redundant variant
keeps a second reverse link. Mixed uses small rings with random chords
and one-way bridges. The single ring exposes the cost of singleton thunks.

At each demand the driver compares site sets with per-allocation reachability
and the partition with a separate full Kosaraju traversal. In SCC mode
columns 9 and 10 (one-based) give component count and vertices scanned by
Tarjan for this demand. Column 7 counts vertices in evaluated component
bodies in the count build. These counters omit work such as rebuilding
incoming lists, which is included in timings.

Each SCC summary gives shape, size, initial and final component counts,
vertices scanned and vertices evaluated across edits, then cumulative
CPU microseconds including opening for Fresh, fixed K6 and dynamic SCC.
The ring adds the specialized rebuild as a fourth time. Each field is
the median over three seeds, with seven timing runs per seed and strategy.

## Can we prove that an internal deletion leaves the SCC intact?

Run `python3 detour.py` after the same build. The optional `detour` driver
disables the arc first, then searches inside its old component for another
path between its endpoints. Such a path can replace every use of the lost
arc. All reachability and component memberships therefore survive, and
there is no need to republish. The search follows linear chains immediately
and queues branches. It inspects at most 256 adjacency entries, including
disabled arcs. If it finds no witness within that budget it runs the same
local Tarjan pass as `scc`. Intercomponent deletions still republish.

The paired trace deletes a reverse link and then its bypass, repeating
this at 16 distinct boundaries. Each odd edit preserves the partition.
Each even edit must split one component. Both drivers check full Kosaraju
and per-allocation reachability at opening and after every deletion.

Each row gives shape, vertices, post-opening Tarjan vertex visits (scc,
detour), then full-session CPU microseconds (scc, detour). The timer
includes the path search. The vertex counter excludes it. Take the median
of eight alternating runs per seed, then the median over seeds 12345–12347.

Local OCaml 5.3 pilot at 4,096 vertices, 32 edits, one full demand per edit

```text
redundant 4096 131072 0 13267.0 1204.0
paired 4096 38016 19008 7115.0 5612.5
ladder 4096 24192 24192 5837.0 6374.0
mixed 4096 1022 254 3619.0 3535.5
rings 4096 480 480 3279.0 3111.5
ring 4096 4096 4096 36274.5 38759.5
bridge 4096 0 0 2402.0 2524.0
spare 4096 0 0 1571.5 1536.5
head 4096 0 0 43918.5 44363.5
tail 4096 0 0 18223.5 17541.0
shortcut 4096 0 0 32631.5 31253.0
```

Redundant links avoid all 32 rescans. Paired deletions halve the vertex
visits and end with 17 components. On the ladder every deletion splits
an SCC, so the probe adds work and the session took longer. On a single
ring, opening the cycle still creates thousands of singleton outputs.
Keep this variant experimental. Small timing differences also occur on
the acyclic controls where the search never runs.
