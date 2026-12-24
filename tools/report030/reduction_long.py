"""Long reduction sessions. Run both widths per job with fixed edit volume."""
import json
from statistics import median
import sys

import loop_reductions as driver
import reduction_repair as repair
from scope_equality import sub

clients = ['combined', 'queued', 'kernel', 'both', 'treepeer', 'peer']
batches = 4096
original = driver.variant

# The editor owns the only write path. A marked Get queues its leaf just
# once, even for repeated writes. Flush before *any* public force including
# an independently named reader, not just the benchmark's ask function.
queue = """let dirty = ref [] in
  let () = flush_leaves := (fun () ->
    let todo = !dirty in
    dirty := [];
    Stdlib.List.iter (fun (i,s) -> settle_leaf i s) todo) in"""
edit = """let settle_leaf i s =
    let _ = i in
    let t = thunk_of s in
    let old = Option.get t.result in
    (* SETTLE *)
    if not (same_value old fresh) then signal s None no_id
  in
  (* QUEUE *)
  let edit (i,v) =
    put sources.(i) v;
    let s = !pending_leaf in
    if s != nowhere then (
      pending_leaf := nowhere;
      (* SUBMIT *))
  in"""
generic = """let fresh = force_slot s t in
    if !counting then st.forces <- st.forces + 1;"""

# One fixed Get per private leaf, with a pure integer kernel. Use the
# current cell even on undo. Keep the edge and the cached value coherent.
kernel = """let x = t.trace.(0) in
    let raw = match x.target.node with
      | N_cell v -> v | _ -> fail "expected a cell" in
    let fresh = match x.action with
      | Get (seen, []) when same_value seen raw -> old
      | Get (_, []) ->
          let v = Obj.repr (weight (i mod width) * quantize (Obj.obj raw)) in
          x.action <- Get (raw, []);
          !e.meta <- !e.meta + 1;
          t.result_meta <- !e.meta;
          t.result <- Some v;
          if !counting then (
            st.gets <- st.gets + 1;
            st.reevaluations <- st.reevaluations + 1);
          v
      | _ -> fail "expected one plain read" in
    if !counting then st.repair_checks <- st.repair_checks + 1;
    set_signaled x false;"""


def generate(method, writes):
    peer = method.endswith('peer')
    base = method if peer else 'combined'
    s = repair.instrument(base, original(base))
    if not peer:
        queued = method in ('queued', 'both')
        block = sub(edit, '(* SETTLE *)', kernel if method in ('kernel', 'both') else generic)
        block = sub(block, '(* QUEUE *)', queue if queued else '')
        block = sub(block, '(* SUBMIT *)',
                    'dirty := (i,s) :: !dirty' if queued else 'settle_leaf i s')
        s = sub(s, repair.flush, block)
        if queued:
            marker = 'let force_named ?(proj = Proj.none) id ='
            s = sub(s, marker, 'let flush_leaves = ref (fun () -> ())\n' +
                    marker + '\n  if observing () then !flush_leaves ();')
        # Sample the O(n) structural audit. Still check every output after
        # every batch and check the two independent public readers and undo.
        s = sub(s, 'let snapshots = ref [] in',
                'let snapshots = ref [] and calls = ref 0 in')
        s = sub(s, 'if testing then begin\n      if !snapshots',
                'if testing && (incr calls; !calls mod 512 = 1) then begin\n      if !snapshots')
    s = sub(s, 'Array.init 128 (fun step', f'Array.init {batches} (fun step')
    s = sub(s, 'Array.make 129 0.', f'Array.make {batches+1} 0.')
    s = sub(s, 'for i=0 to 128 do', f'for i=0 to {batches} do')
    # Avoid formatting millions of input integers. Each runtime checks
    # every answer against fresh sums and publishes all row answers.
    s = sub(s, 'if testing then Array.iter record initial;', '')
    s = sub(s, 'gold.(j)<-v; record j; record v', 'gold.(j)<-v')
    if writes == 3:
        # Identical final values and positions to the one-write stream.
        # Include all intermediate writes in timing and heap replay.
        s = sub(s, 'let edits =', '''let burst edit (i,v) =
  edit (i,v lxor 4); edit (i,v lxor 6); edit (i,v)
let edits =''')
        s = sub(s, 'Array.iter edit edits.(i-1)', 'Array.iter (burst edit) edits.(i-1)')
    return s


def summary(writes):
    times, heaps = {}, {}
    for line in sys.stdin:
        tag, _, raw = line.partition(' ')
        if tag == 'COUNTS':
            w, k, seed, m, rows = json.loads(raw)
            n = 16*k*(1 if m in ('queued', 'both') else writes)
            for i, row in enumerate(rows[1:], 1):
                assert row[0] == writes*16*k and row[1] == n, (m, i, row)
                if i % 8 and n == 16*k:
                    assert row[5] == row[4] == n
            if seed == 17:
                print('WORK', m, [sum(col) for col in zip(*rows[1:])])
        if tag == 'HEAP':
            w, k, seed, env, m, base, first, last = json.loads(raw)
            heaps[env, m, seed] = [base, first, last]
        if tag == 'TRACE':
            w, k, seed, rep, env, m, trace = json.loads(raw)
            times.setdefault((env, m, seed), []).append(trace)
    for env in ('chrome', 'native'):
        curves = {}
        for m in clients:
            runs = [times[env, m, seed] for seed in (17, 42, 73)]
            assert all(len(r) == len(clients) for r in runs)
            curve = [median(median(t[i] for t in r) for r in runs)
                     for i in range(batches+1)]
            curves[m] = curve
            repair_ms = median(median(t[-1]-t[0] for t in r) for r in runs)/1000
            memory = [heaps[env, m, seed] for seed in (17, 42, 73)]
            print('RESULT', json.dumps([w, k, writes, env, m,
                  [curve[i]/1000 for i in (0,128,512,1024,2048,batches)],
                  repair_ms, [median(col)/1e6 for col in zip(*memory)]]))
        for m in clients[:4]:
            for other in clients[4:]:
                losses = [i for i, (a,b) in enumerate(zip(curves[m], curves[other])) if a >= b]
                start = max(losses, default=-1)+1
                print('LEAD', env, m, other, start if start <= batches else 'none')


if __name__ == '__main__':
    writes = int(sys.argv[2])
    assert writes in (1, 3)
    if sys.argv[1] == 'summary':
        summary(writes)
    else:
        width, k = int(sys.argv[1]), int(sys.argv[3])
        repair.extend(driver.plans)
        driver.clients = clients
        driver.variant = lambda m: generate(m, writes)
        driver.main(width, k, clients, driver.variant, long_batches=batches)
        space = driver.space_source

        def replay(m, web):
            s = space(m, web)
            return sub(s, 'Array.iter edit batch', 'Array.iter (burst edit) batch') if writes == 3 else s

        driver.space_source = replay
        driver.measure_space(width, k)
