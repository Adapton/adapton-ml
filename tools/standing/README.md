# Adapton Standing Demand

This comparison reports ordinary Adapton, Adapton Standing Demand and Jane Street Incremental (JSI). Fresh and the ordinary fixed graph are diagnostic controls. The workflow posts session, opening and repair tables. Rebuild them with `python3 tools/standing/summary.py --scope < standing.log`.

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
drains buckets from zero to the highest scheduled level, skipping empty
buckets and deduplicating joins. This can scan many empty levels on deep
chains. Each job runs at most once per settlement. Physical equality
stops propagation by default. A custom equality must preserve everything
consumers can observe. Internal nodes have no individually named entries.
History records the boundary, including clock puts and ordered reads.
Standing.evaluations counts work that the current History cannot show.

Keep names unique, use immutable values, and make callbacks pure. Do not
perform dynamic forces inside maps or write inside imports. Keep feedback,
including dependencies that leave a region and return, outside the region.
Build another region after reset or a failed computation. Scratch execution
of an existing region is unsupported. The API does not enforce purity.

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
summary command as well. The workflow focuses on scope.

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
