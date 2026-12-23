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
