# Sorted output demands from Report 027

From the repository root, with OCaml 5.2, run

    opam install dune incremental.v0.17.0 mtime.2.2.0
    opam exec -- dune build --profile report030 tools/report030/demand/demand.exe
    python3 tools/report030/demand/run.py

Append first, 10, 25, 50 or 100 to select a demand. The executable takes seed, demand, client (fresh, adapton, incremental or structural) and mode (time or check).

The inner computations and driver come from the [balanced sticky construction](https://github.com/Adapton/adapton-reports/blob/856864d8ceb5868537f889a07f5c2c2829301709/reports/025/sweep.sh) and the [Report 027 executable sources](https://github.com/Adapton/adapton-reports/tree/856864d8ceb5868537f889a07f5c2c2829301709/reports/027/ports). Sorts hosts the existing sticky output tree, deferred first chunk, rank filter and direct baseline. Demand contains the shared generator, compact indexed handles, single replacement and single root request. No reports checkout or rendered listings are required.

Use K10 for the first chunk and K9 otherwise. The random streams pick 128 distinct replacement positions and their new values. The answers include original positions, even for ties. Before timing, compare the whole result after each operation to an independent stable ordering through the next original cut. The 100% case checks every item. Timed runs use the monotonic clock, Adapton Timing mode, seven seeds and four rotating client orders. Source symbols, original cuts and the schedule precede setup. Each trace includes building the index and first result. Times are cumulative nanoseconds.

The peer maps the same balanced splits, indexed patches and guards to watched inputs and merges. It uses immutable sorted arrays, trimming at the root, while Adapton can stop its stream at a chunk boundary. A second pass is demanded only if the initial guard is insufficient. Fresh uses selection and prefix sorting at partial demand and a stable sort for full output. The comparisons include representation and merge strategy as well as engine costs.

The incremental line uses the default physical cutoff. The structural line compares immutable runs by contents at leaves and forks. The map graph, filter, fallback, root and leaf input edits remain the same. Run both in the same rotation as Fresh and Adapton.
