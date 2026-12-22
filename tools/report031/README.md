# Resolved connections in the K3 dense product

Install the dependencies listed in ../report030/blocks and from a committed checkout run python3 tools/report031/run.py A and repeat for B. Each command builds disposable archives. No production APIs change.

Use the polished OCaml matrix source from ../report030/blocks. Dimensions 128 and 512, K3, seeds 12345 through 12347. The editor omits one contribution in the indicated matrix, demands the full product, restores that entry and demands again. Repeat for 16 pairs. Preserve the random stream, cuts, tie rule, tile recursion, output and fresh integer oracle. Baselines are Fresh, Jane Street Incremental and ordinary Adapton. All Adapton runs use the same engine with lookup factored out of the read and put helpers.

The build runs emit.ml before compiling the matrix clients. It knows dimensions and symbol rules only. It emits immutable OCaml constants with the original K3 partition, split tree, tile arguments and prehashed names. Plan links closures to that tree, using ordinary memo and get. Bound also reserves graph slots in the current session before the opening demand. It runs the same put, force and read semantics through those slots. Each closure checks its graph, and memo checks the current space. It falls back to the API on mismatch. No mutable graph is generated at compile time. Both variants use a fixed shape for this session. The proof obligation for changing the shape is outside this specialization.

Input generation, executable loading and offline generation precede timing. Count input packing, schedule preparation, graph binding and first demand in opening cost. Each LINK row gives size, side, seed, client, rotation and payload. Rotation -1 holds 33 diagnostics of slot lookups, reclaimed edges, new edges, constructed symbols and allocated bytes. Check all entries after reading the counters. Clean rotations hold preparation ns and binding ns followed by 33 cumulative ns readings from before preparation. Ordinary Adapton creates most of its graph on first demand. Each client takes every starting position. Compare methods within the same job.

Compare all three serialized Adapton histories at the first seed per size and side. Check work and answers in a separate run. Do not infer elapsed time from the diagnostic build. The temporary engine is strictly for this fixed workload.

## Repeating an unchanged child put

Fixed specializes Bound's matched put. A private body token and space must still match the installed thunk. A miss runs full installation. An equal but independently installed body can miss safely. Each hit reuses the prepared Put action, advances meta-time and records the allocation edge before forcing, even for a dirty child. Dropping the edge could lose a later signal to the parent. Neither a fixed shape nor a matching body says the result is clean.

For the additional paired test use rotations 10 through 19 only. Bound and Fixed alternate first position by seed and repetition. Include preparation of the reusable witness in opening cost. Fixed diagnostic rows append matched shortcuts and full installations. Check that every opening child takes the full path and every edit uses only hits. Compare Fixed histories to ordinary Adapton on the same first seed. The original five-way timing rotations remain separate.
