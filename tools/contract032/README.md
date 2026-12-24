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

## Follow-up · remember the installed definition

The third build, installed.patch, is an independent alternative to engine.patch.
On a matching put the slot can keep an older equal node. Capture that slot's
actual node before forcing. Its body and space are immutable. Identity now
discharges both definition checks while that node survives. On replacement,
compare definitions as before, including after recursive repair. Keep result
equality and cleanliness checks. Reuse the slot from installation and let memo
finish the pending action once. History and top-level calls still use two steps.
This assumes the usual immutable values, including thunk arguments.

    VARIANT032=installed python3 tools/contract032/run.py "$d" > installed.jsonl
    python3 tools/contract032/diagnose.py "$d" > counts.txt
    python3 tools/contract032/confirm.py "$d" installed.jsonl > confirm.jsonl

Use the same CPU affinity for both timing commands. The final command requires
the completed nine-client run. It repeats the timed processes 24 times per
seed and build, alternating order and rotating seeds. Only opening and final
microseconds are retained. For diagnosis, separate copies of each build
count calls to alloc_same from repair_trace and the subset reaching a thunk
argument with distinct physical identity. These counters exclude ordinary
puts and result equality. Output fields are build, demand, seed, calls and
distinct arguments. A distinct argument can still fail comparison immediately.

## Integrated replay

On this revision the library uses installed-node contraction in both fast
modes. The demand benchmark also shares intact output arrays. build.py
reverses these changes in its disposable control builds. For the isolated
installed-node trial use revision d622851d1ff5a3aaa4e852bb9760c500e97adcbe.

With a full git checkout, OCaml 5.2, dune, incremental.v0.17.0 and mtime.2.2.0,
run opam exec -- python3 tools/report030/integrated.py sort10 from a committed tree.
Other groups are sortfirst, sort25, sort50, sort100, geometry, scope and matrix.
Before uses f8738a0, preceding the input overlay. Current, Fresh and peers
use HEAD. Each seed checks every answer before cyclic timing rotations.
PAIR records contain case, seed, rotation, method, live bytes and cumulative
nanoseconds. Rotation -1 uses a separate diagnostic build and records
cumulative allocated bytes instead. Live bytes include prepared inputs,
runtime roots, answer and editor after a final major collection. The probe
itself adds small allocations. Never use its timestamps.
