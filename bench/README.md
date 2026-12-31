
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

## Report 45 width sweep

Install Python 3.10 or newer. Run on an idle machine with stable power.
Use a new pair of filenames per run. Record compiler, revision, build profile,
power and load alongside them. Without arguments the command checks five
demands across three widths at 10,000 entries with one seed.

    adapton-bench-mergesort-ocaml --sweep --size 10000 --demand first >raw.jsonl 2>summary.jsonl

Omit --demand for all demands or --size for the five published sizes.
Omit both to run the full width experiment. This can take hours.
The runner checks every answer against an independent sorted order and
requires matching chunk counts and prefix lengths within each group.
Then it rotates client order for three timed trials per seed and three seeds.
Each raw line contains size, demand, seed, trial traces in cumulative
nanoseconds, K and the input chunk count followed by all answer lengths.
Check the exit status before importing summary.jsonl in the benchmark dashboard.
A failure writes diagnostics to stderr and stops the sweep.

For each client take the pointwise median over trials and then over seeds.
Compare against Fresh at the same K. First is the first strictly cheaper edit,
sustained is the earliest edit after which every observation stays cheaper
(including that edit), and speedup divides final Fresh time by repair time.
Zero includes setup. A null crossing means no lead of that kind.
Changing K can change the answer length. Compare within each port.

The OCaml driver uses Level and Fresh. Full demand uses the dedicated Full.sort and Fresh stable sort. Rust also measures Mrope and requests the last rank for full demand. The OCaml sweep uses the same inputs and correction schedule.
