# Adapton Standing Demand

This comparison reports ordinary Adapton, Adapton Standing Demand and Jane Street Incremental (JSI). Fresh and the ordinary fixed graph are diagnostic controls. For the original checker tables, pipe the output of `python3 tools/standing/run.py --scope` to `python3 tools/standing/summary.py --scope`. The current workflow measures a bounded buffer per region.

## Region buffer

Use a full checkout including 1ba40d6 and bcc60c1. The driver reads
those revisions with git show to compile the earlier queue controls.
Run `opam exec -- python3 -u tools/standing/probe.py` in the workflow
environment. Run again with `--sizes` for the Deferred capacity sweep.

| Queue | Export | Deferred |
| --- | --- | --- |
| Fork, list buckets (1ba40d6) | forked | shared |
| Links, one per job (bcc60c1) | prior | previous |
| Buffer, 16 per region | standing | deferred |

The primary run rotates these six clients with peer (JSI). The capacity
run rotates small (4), medium (8), deferred (16), large (32) and peer.
Only the capacity changes in the three generated variants. Use the JSI
control within each run. WORK counters after the fork count give peak
pending jobs, spill events and insertion shifts before the JSI counters.
The capacity run counts the smallest variant. Both runs require matching
work and peak occupancy with list buckets, zero remaining pending jobs
and matching recomputed and changed counts with JSI.

The opening goes directly into list buckets. Subsequent repairs insert in
descending height order in a fixed array and pop from its end. Ties keep
the previous last-in-first-out policy. On overflow, transfer all pending
jobs to list buckets and stay there until the batch finishes. The next
repair can reuse the array. This leaves the height masks and fallback
buckets allocated. The capacity bounds only the extra buffer, not the
graph or the maximum size of a batch.

## Multiple consumers and reusable links

At bcc60c1 use `opam exec -- python3 -u tools/standing/probe.py` in the workflow
environment. Each group below uses the same fixed graph and source edits.

| Dispatch and storage | Export | Deferred |
| --- | --- | --- |
| Sole consumer, list queue (c9b544a) | prior | previous |
| Multiple consumers, list queue (1ba40d6) | forked | shared |
| Multiple consumers, reusable queue links | standing | deferred |

The seventh client is JSI (peer). Run seven cyclic starting orders per
seed. Hold dispatch constant between the last two rows. On 1ba40d6 the
same command measured just the first two rows and JSI, with five
rotations and the second row named standing and deferred.

When a value changes, visit each distinct parent once. A selected, unqueued
parent can run directly if it has only that input or if all its inputs
are current by height. At a fork cap the safe height at the next level
and send any further work through the queue. This limits stack growth
and keeps a short branch from running a join ahead of its longer sibling.

Each job has a prebuilt option pointing to itself and a mutable link to the
next pending job. Removing a job clears the link before running it. The
queued bit prevents two simultaneous insertions. The buckets and masks are
still allocated during construction. This removes queue entry allocations,
not allocations of values, maps or the graph itself.

WORK adds a direct-at-fork count just after the direct frontier count below.
In the first follow-up only, the previous insertion count precedes the new
one. In the latest run both queues must match on all seven work counters.
ALLOC rows report native Gc.allocated_bytes differences around each edit
and demand accumulated over 128 repairs in check mode. They exclude the
oracle. Compare differences, since the probes also have a cost. Chrome
reports elapsed times only. The instrumented copies run separately.


## Direct parent recomputation

At c9b544a use `opam exec -- python3 -u tools/standing/probe.py`. The driver compares
JSI (peer), indexed Export before and after the change (prior, standing),
and Deferred before and after (previous, deferred). The previous scheduler
is reconstructed from the implementation and matches the pre-Loop section
of standing.ml at 165e409. Each run keeps opening, the first 128 repairs
and the next 1,024 repairs separate, as below.

An unqueued, selected sole parent may run directly if it is unary, if
no work remains, or if it is at the next height after a completed bucket.
A chain carries the original safe height forward. Traversing a unary
map does not prove another child of the next join is current.

After the schedule and seed, WORK gives first omitted slot, chunk count,
queue insertions, jobs, cutoffs, direct unary steps, direct non-unary
steps with no work remaining, direct non-unary steps at the frontier and
the five JSI counters described below. Checking asserts agreement on job
and change counts with the old queue and JSI, and accounts for every
evaluation. Counts use separate check paths.

Experimental implementation of [standing demands](https://github.com/Adapton/adapton-consensus/pull/53).
No change to the standard or the meaning of ordinary thunks.

```ocaml
open Adapton
module S = Standing
let price = cell (Symbol.text "price") 4
let r = S.create ~clock:(Symbol.text "cart-clock")
let qty = S.input r 2
let unit_price = S.import r (fun () -> get price)
let cost = S.map2 (S.watch qty) unit_price ~f:( * )
let bill = S.thunk ~name:(Symbol.text "bill") cost
let display = thunk (Symbol.text "display") (fun () -> force bill) ()
let g = S.group ()
let o = S.observe g bill
let () =
  put price 5;
  S.set qty 3;
  S.stabilize g;
  assert (force display = 15);
  S.release o;
  put price 6;
  assert (force display = 18)
```

## Two independent choices

Use Standing.thunk for a computation with fixed pure wiring. It seals the
ancestors of a single result and returns an ordinary named thunk.
Observe any root to request its value after each explicit batch. Multiple
observers may share a root. Without an observer a force still repairs it.
A force between writes observes the intermediate state.

An owned input has a fast path. Standing.set queues that source once and
writes the region clock to signal ordinary readers. For other inputs use
Standing.import with ordinary get or force. The surrounding thunk records
the imports in creation order. Its normal repair can discard obsolete
dependencies. When its body reruns it reads *all* active imports to
recreate the trace. This cost can matter. A changed clock can signal an
outside reader even when an internal cutoff later preserves the result.

A source has height zero. A map sits one level above its highest input.
Only reachable jobs have parent links. During a batch the scheduler
stores a mask per 16 heights. Setting a bucket's first job marks its bit.
Drain the lowest set bit, then read that mask again. A parent can become
ready in this word or a later word, never a completed one. Empty groups
still cost a mask read each. Queued flags coalesce duplicate signals. Each job runs at most once per settlement. Physical equality
stops propagation by default. A custom equality must preserve everything
consumers can observe. Internal nodes have no individually named entries.
History records the boundary, including clock puts and ordered reads.
Standing.evaluations counts work that the current History cannot show.

Keep names unique, use immutable values, and make callbacks pure. Do not
perform dynamic forces inside maps or write inside imports. Keep feedback,
including dependencies that leave a region and return, outside the region.
Build another region after reset or a failed computation. Scratch execution
of an existing region is unsupported. The API does not enforce purity.

## Fixed graph repair experiment

For the queue comparison check out 58d4d2d. Use `opam exec -- python3 -u tools/standing/probe.py` in the workflow
environment. The four schedules and checker are the same as the scope
comparison. Each client uses the JSI environment chain. Cross the two
queue policies with the two ways of observing the root.

| Driver | Queue | Observer |
| --- | --- | --- |
| peer | JSI | JSI |
| scan | dense | named export |
| standing | indexed | named export |
| direct | dense | terminal |
| local | indexed | terminal |

The benchmark reconstructs a dense queue in the driver for comparison.
The indexed timing paths use the actual Standing module. Counter-instrumented
copies run only in check mode. For each seed and runtime, check the entire
result at opening and after every edit of the original 128-edit stream.
Assert the same number of job executions and occupied heights in both queues.

WORK rows give case, runtime, seed, first omitted zero-based slot, chunk count,
enqueue attempts, insertions, jobs, cutoffs, dense height checks, empty checks,
clock writes and reads, mask tests, occupied heights and JSI state counters
(recomputed, changed, direct because of one child, direct because of minimum
height, stabilizations). All counters exclude opening.

PROBE rows contain JSON arrays of case, runtime, seed and a dictionary
of five rotations per client. Each triple is microseconds for opening,
first 128 repairs, then 1,024 more repairs from eight repeats on that graph.
Take medians over rotations then over seeds. Sum intervals within a sample
before aggregating session time. New pages and processes isolate samples.

Use `Standing.observe_local group result` only for a terminal, input-only
region. It rejects imports and seals the graph without a named export.
Standing.set still queues edited sources. No clock writes or boundary
forces are needed. Reading a live observer settles pending edits even
before stabilization. Use Standing.thunk when an ordinary consumer must
be able to force the result or when the region imports outside values.

## A direct observer with an ordinary named export

At 165e409, run the same probe command. The measured
clients are peer, standing, local, deferred and periodic. The last two
replace scan and direct. The dense counter runs are still check-only.

Standing.observe_export returns a named thunk and a direct observer of
one input-only region. The direct observer drains pending work, as in
Local. The first ordinary force also reads a clock. The next input edit
signals it once. Further edits continue updating the local queue without
writing that clock again until the ordinary export runs and reads it again.
A released observer does not prevent an ordinary force.

Deferred registers the ordinary export without forcing it. Periodic uses
the same direct observation and also forces the ordinary export at opening
and every 16 edits. It reports the ordinary answer on those demands.
Neither supports imports. Use Standing.thunk for general mixed graphs.

## Experiment

Run `opam exec -- python3 -u tools/standing/run.py` using the versions in
[the workflow](../../.github/workflows/standing.yml). Timings are cumulative
microseconds in fresh processes or Chrome pages. Charge construction and
observation at zero and every write and demand through edit 128. Rotate
all clients over three seeds. Run the source drivers' full answer checks
separately. Use medians across rotations per seed and then across seeds.

The harness generates two controls from each Report 030 JSI client.
Fixed uses ordinary Adapton nodes. Standing demand uses owned inputs and fixed
heights. They copy the same operators and output representation, so
compare those two to isolate the implementation of a fixed graph.
The treatment includes input representation, wiring, equality and
scheduling. It does not isolate a priority queue alone.

* Scope at 50k uses one and eight spellings. At 100k with eight spellings,
  run both ordinary edits and edits removing the binders with the most
  uses in later chunks. Reconstruct this ranking from each check output.
  The primary Standing rows use the original checker and its publications.
  The peer-shaped control stays in the raw log as `standing`.
* Reversal at 50k keeps the K10 omission and restoration schedule.
  The original publishes a stream and tree. Both controls produce
  the peer's tree and check chunk identities and contents.
* The 100k mergeSort driver uses packed keys exceeding 32 bits, so run
  it natively. First chunk uses structural cutoffs on sorted nodes.
  Full demand uses physical cutoffs for Standing. Ordinary Adapton always
  applies its own structural repair checks. Include both JSI policies.
  Only fixed demands are supported. If a trace requires constructing
  the lazy alternative after sealing, the Standing control will fail.
  The original sort and both JSI clients retain their fallback.

Graph search remains a separate question. Establish a polished trace
and a measured JSI advantage before drawing conclusions about it.

## Standing demand for the original scope algorithms

Run `python3 tools/standing/run.py --scope` in the workflow environment.
Omit the flag to include reversal and both sorts and omit it from the
summary command as well. The separate probe runs just the matched graph.

Standing.loop uses source order as the fixed rank of each chunk. It
reuses Loop's construction of step thunks and destination cells. It
replaces only the traversal tree. Registration forces each chunk once.
When ordinary signaling marks an edge in one of these thunks, an index
records its rank. At the end of a batch, the group takes the least pending
rank and forces that thunk. Writes can wake later readers during repair.
Repeated signals for the same pending rank coalesce. Importantly a step
can return the same environment handle and still change a cell that a
later step reads. The schedule listens to the actual DCG signals.

Use this mode for a fixed sequence with unique names, editor writes to
inputs and forward-only publication. Stabilize before inspecting the output
cells. Release removes the scheduling index entries. This is an editor
observation of an ordered loop, not a pure map body or a new History event.

For each client the driver retains the source chunks, original step,
check, read/lookup, direct/general and output functions. The only
instrumentation inside the step is a check-mode log of chunk indices.
The run checks all outputs against the independent oracle. It also checks
the exact sequence of evaluated steps per demand against ordinary Adapton
for the same algorithm, and across native and Chrome. STEPS records give
the opening count, total repair count and maximum per edit. Timing runs
exclude the log and oracle. Compare sd-general with general, sd-bespoke
with bespoke, and both with peer on the identical schedule.

### Two live outputs

The standing_region test uses Standing.pair to demand two outputs of a
shared graph independently. A release drops a demand. It keeps cached
values and dirty flags for later ordinary forces. Each wrapper refresh
scans its dependency set and checks imports to retain its own read trace.
The shared clock can wake either wrapper. Evaluation counts exclude these
scans and wrapper checks. This is a semantic test, not a timing result.
