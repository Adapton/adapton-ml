# Report 032 · Space cost of memo

Use a clean checkout with OCaml 5.3, a C compiler, patch and Python 3.
From the port root run

    d=$(mktemp -d)
    python3 tools/contract032/build.py "$d"
    python3 tools/contract032/run.py "$d" > edges.jsonl
    python3 tools/contract032/share.py "$d" > copies.txt
    VARIANT032=share python3 tools/contract032/run.py "$d" sort10 sort100 > arrays.jsonl

The two native builds differ by engine.patch only. Both keep the original
memo call sites. The experiment targets the Timing and Performance paths
inside a thunk. History and top-level demand retain the original behavior.
The new action stores the allocation and observed result. During repair it
checks allocation before the child force, and rechecks it afterward in case
the name changed. Run check.ml in both builds to cover equal results,
changed results and replacement of a child by a different body.

Use the existing Report 030 driver sources. Omit Incremental-only code and
use process CPU time in place of Mtime. The independent validators run in
separate processes before each set of timings. No engine changes are installed.
run.py allows an optional list of job keys after the build directory.
Each JSON line gives job, seed, repetition, build and measurements. Repetition
-1 gives process allocated bytes, live words after a major collection and
final graph node and edge counts. Other rows are cumulative microseconds
from the client's opening through each edit and demand. Sum within a run
before taking medians. The input and schedule are shared across builds.

The separate share build starts from stock. Reuse a published sort chunk
only if no separator or wrapped identity has to be removed. The driver treats
chunks as immutable. The audit build counts output array slots copied,
slots eligible for sharing and slots copied to apply input patches. It runs
outside the timing comparison. The two variants are never combined here.
