# Whole products and point-region trees

From the repo root with OCaml 5.2, install and run

    opam install dune incremental.v0.17.0 mtime.2.2.0
    opam exec -- dune build --profile report030 tools/report030/blocks/{matrix,quad}.exe
    python3 tools/report030/blocks/run.py matrix
    python3 tools/report030/blocks/run.py quad

The executable sources derive from [022/polish/scaled.ml](https://github.com/Adapton/adapton-reports/blob/a1d40d708c72707076381bd1af76838a5aa4b5e0/reports/022/polish/scaled.ml) and the [024/points scale build](https://github.com/Adapton/adapton-reports/tree/a1d40d708c72707076381bd1af76838a5aa4b5e0/reports/024/points). Each .ml client contains its generator, Fresh and Adapton computations, Incremental translation and edit/demand driver. Replay supplies the shared clock and loop. No report checkout is needed.

Matrix omits then restores one entry in A or B, demanding all tiles at K3. Check every entry against the reference product minus the missing contribution. Quad omits then restores one ID at K9, demanding the sparse root. Compare every bucket and its ordered contents to fresh classification. Checks run separately with assertions enabled. Incremental uses watched block variables and a fixed map2 reduction. For quad it caches immutable pairs per join path and fuses the last join into immutable sparse output. Adapton publishes named cells. No downstream range reader is timed.

Rows give dimension or point count, side or distribution, seed, repetition, client and cumulative wall nanoseconds from setup through each demand. Input generation and process startup are excluded. Matrix includes packing and schedule generation. Quad generates the schedule with the input. Each repetition rotates the clients. Historical CPU timings and quadtree repetition counts differ from this paired wall-clock run.
