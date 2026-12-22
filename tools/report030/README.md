# Report 030 · OCaml

From the repository root run `opam install dune incremental mtime` and
`opam exec -- dune build --profile report030 tools/report030/trial.exe`.
The opt-in profile keeps the comparison packages out of the library.
Pass `adapton`, `incremental` or `fresh`, a [Report 030](https://github.com/Adapton/adapton-reports/tree/main/reports/030/study) plan path, and `check` or `time`.
Each process executes one complete trace. Only the check pass writes answers.
The timed pass reports nanoseconds per demand, including construction at zero.
All three methods share the same operators. The fresh control recomputes each
node once in topological order. Incremental uses structural cutoffs and one
observed root. Adapton uses a cell for each input and a thunk per operation.

## Compare an engine change

[Compare OCaml repairs](../../.github/workflows/compare030.yml) runs the
released Report 030 driver with both engines on one host. The baseline is
the merge of #23. The third series uses Jane Street Incremental v0.17.0.
Each method must match all 137 answers before timing its trace. The runner
rotates process order over 24 repetitions and saves individual nanosecond
measurements. The first demand includes graph construction. Subsequent
demands include the writes and repair. The summary takes medians separately
for startup, all edits, and the full trace. Ratios above one favor the
candidate. Measurement noise is particularly important on the short plans.

With the four checkouts and builds from that workflow, run from their parent
directory using the following commands.

```sh
trial=_build/default/tools/report030/trial.exe
PYTHONPATH=standard/tools:reports/reports/030/study python3 candidate/tools/report030/compare_engines.py \
  baseline/$trial candidate/$trial times.json
```
