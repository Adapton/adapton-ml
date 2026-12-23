# Passing an observation from repair to reevaluation

Run python3 tools/fusion031/run_fusion.py A and B separately, and python3 tools/fusion031/scope_checks.py for the untimed scope study. Use the dependencies in .github/workflows/fusion.yml from a committed checkout. All modifications are to disposable builds.

## Product

Use the same K3 Report 030 product, cuts, edit stream, drivers, compiler and timing boundaries as tools/separate031. Ordinary Adapton and Jane Street Incremental run in the same binary. Separate uses bound slots, inline observations and separate edges. Fused specializes Separate. On a failed whole-cell test, or a changed child force that finished cleanly, return a one-use observation to the reevaluation frame. This frame may consume it only for that slot and operation with no intervening signal. A fresh miss gets no observation. A frame is discarded on return or exception. No dependency check is predicted to fail. Still perform the put, edge recording, meta-time ticks and logical force or read. The fixed input cells, unique child names, non-reentrant tree, no graph or space changes, no editing during a demand and no competing writers are essential. This is not a general API.

Verify every output entry independently and compare serialized histories against ordinary Adapton at every seed for each size and side. In diagnostic builds also check each shortcut against the current cell or clean child by physical identity. Compare Separate and Fused counts at every step. LINK rows follow tools/arena031. Append aligned repairs, logical gets, forces, puts, reuses, cell loads in get, force_inner entries, forwarded gets, forwarded forces, passing checks and failing checks. Diagnostic assertions read values outside the measured path. The allocation column includes any observation and frame costs. The peer's Adapton-specific counters are inapplicable. Time four clean builds/clients on a balanced schedule with 12 rotations per seed.

## Scope

Use stock Report 030 single and scope clients at 100K K9 with their original drivers plus the existing eight-name reach schedule. No fusion. Compare each answer to the existing full oracle. After demand, compare signed binding IDs to the preceding answer. Changed entries count changes of binder or type. Changed signs count type changes. A zero in this output denotes a binder slot, including an omitted declaration. Neither metric says whether a particular edge check succeeded. Instrument the test itself in the ordinary engine and distinguish successful checks from whole aligned repairs.

SCOPE rows give spelling count, schedule, seed, client and 128 steps. A step lists edit number, slot, changed entries, changed signs, checks, alignments, aligned repairs, reevaluations, then successes and failures for each of get, force and put in that order.
