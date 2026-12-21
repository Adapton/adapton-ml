# Report 030 · OCaml

From the repository root run `opam install dune incremental mtime` and
`opam exec -- dune build --profile release tools/report030/trial.exe`.
The optional executable keeps the comparison packages out of the library.
Pass `adapton`, `incremental` or `fresh`, a [Report 030](https://github.com/Adapton/adapton-reports/tree/main/reports/030/study) plan path, and `check` or `time`.
Each process executes one complete trace. Only the check pass writes answers.
The timed pass reports nanoseconds per demand, including construction at zero.
All three methods share the same operators. The fresh control recomputes each
node once in topological order. Incremental uses structural cutoffs and one
observed root. Adapton uses a cell for each input and a thunk per operation.
