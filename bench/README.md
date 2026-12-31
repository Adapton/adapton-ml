
## Reproduce the dashboard

Run with Python 3.10+ on an idle machine. Use --list to see supported cases,
--case ID and --size N to narrow the run. Record the revision, build flags,
compiler, power profile and load in --note. Choose a new file for each run.
The JSON Lines include answer checks, timing samples and comparison results.
A review flag invites examination of the sustained crossover and final gain.
Invalid runs supply no performance evidence. Grades require human review.
Coverage is limited to the native refresh cases listed by the runner.

From the repository root with package dependencies available in the switch, run

    dune build --profile release @install
    dune exec --profile release adapton-bench-replay-ocaml -- --list
    dune exec --profile release adapton-bench-replay-ocaml -- --output ocaml.jsonl --note "my machine and build"

After installation use adapton-bench-replay-ocaml directly.
