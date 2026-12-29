# Repair costs in the Report 36 checker

Local experiment on 29 December 2026. Open repair-costs.html offline.
Run bash /path/to/scan89/reproduce.sh from an adapton-ml clone based on
890bdee. Uses OCaml 5.4.1, Dune release, incremental v0.18~preview.133.03+642,
mtime 2.2.0 and Python 3. Linux i7-1165G7, CPU 0, AC balanced. The package
includes native drivers from the indexed editor experiment, the engine
source and published Report 36 logs for panel checksums. No network access
needed once dependencies and the repository are present.

## Experiment 1

K=9. Each initial binding removal is followed by restoration. A cycle of
64 such pairs repeats 25 times. A panel counts negative results in the
edited chunk every ninth edit including zero. Direct uses Standing's
ordinary panel with a tree. Hybrid uses indexed Standing outputs with
one lazy panel thunk per chunk. Peer uses Incremental and a result tree.
All run the same slot checker. Compare each with its own fast version
which fills a fresh array in a for loop in place of Array.mapi. This is
a shared checker optimization. The change does not isolate callback cost
from array construction or compiler effects.

The script run.py records 432 sessions in times.csv. Per client,
case and seed, six rotating trials alternate base and fast. Opening is
construction plus the initial answer. Full includes all 3200 edits and
panel reads. Late covers edits 1153 to 3200. Medians across trials,
then seeds 17, 42 and 73. Every timing checksum agrees with the archive.
Separate verification compares each slot at opening and after each edit
in the first 128-edit cycle. The 12 input signatures match the indexed
editor study.

profile.csv records 108 separate diagnostic runs on the original checker.
No added diagnostic instrumentation runs inside the timing experiment.
The scan timer encloses the checker body including result allocation.
The repair timer covers the edit and stabilization before the optional
panel read. Both exclude opening. Counters and clock overhead affect these
estimates. Panel time includes checking whether the panel is due and clock
overhead. The remainder of repair time includes scheduling, propagation,
output maintenance and instrumentation. Environment and result operations
are counted separately, not individually timed. Exports counts environment
map executions. Overrides counts outputs differing from the incoming
binding, not from the previous edit. Joins counts result-pair constructions.
Downstream slots belong to chunks other than the edited chunk.

## Experiment 2

sweep.csv gives 300 separate sessions at levels K=6 through 10, five
rotations per seed. Compare Standing direct and Incremental peer using
the loop, two 100k eight-name workloads and no panel. The panel's count
would otherwise cover a different range at every K. Freeze the binder
addresses chosen at K=9, including Reach's ranking across the original
chunk boundaries. Each level is checked against the sequential oracle
over the complete first cycle. K is a symbol-level threshold, not an exact
chunk size. The main setting of Incremental's maximum height (8192)
failed at K=5. deep.csv compares K=5 and K=6 separately with the limit
raised to 16384, six trials each, 144 sessions. Do not combine the timings.
A second CPU ran one failed K=5 capacity probe during the main sweep.
Reported minima compare measured horizons only and do not establish
the exact crossover or an optimum for other workloads.

The branch stages the engine and tests as well as the study. Run
`dune runtest --profile release` from its root. For the measurements,
`bash tools/standing/scan89/reproduce.sh` creates a scratch tree from
the checked-out research commit. The source list
in sources.sha256 guards the native clients and scripts. The archived
Report 36 logs provide expected panel checksums only. The OCaml drivers
originate in tools/standing/observer.py with the indexed client extension.
The matching ordinary API audit is in adapton-consensus at f38c6b9.
