# Report 030 · Polished OCaml clients

Run the following from the repository root with OCaml 5.2 and Python 3.

```sh
opam install dune incremental.v0.17.0 mtime.2.2.0
opam exec -- dune build --profile report030 tools/report030/polished/{single,scope,reversal}.exe
python3 tools/report030/polished/run.py
```

The [driver](polished/run.py) checks every answer before timing. It reports cumulative CPU microseconds, including setup at zero and one indexed edit and one full demand thereafter. Each log row gives the schedule, size, spelling count (zero for reversal), seed, round, client and 129 timestamps. The peer is Jane Street Incremental. Timing mode disables Adapton counts and history.

* [Single spelling](polished/single.ml) and [eight spellings](polished/scope.ml) carry forward Report 026 scope.ml and multi.ml from adapton-reports 4316da29. General uses a depth-one trie and Bespoke publishes direct exports. Both share the scanner with Fresh and Incremental. K9, three seeds, four rotating orders. The additional 100K schedule sets SCOPE_EDITS=reach to rank binders by later-chunk uses. Only edit selection changes.
* [Reversal](polished/reversal.ml) carries forward Report 022 study/reverse.ml at the same revision. Each method reverses the same K10 chunks, including an optional missing slot. Three seeds and three rotating orders. The check pass compares item identities, names and lengths.

For a single trace run `_build/default/tools/report030/polished/scope.exe check 50000 9 17 general 8`. The historical graph driver below remains available for reproduction.

## Earlier plan experiment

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
