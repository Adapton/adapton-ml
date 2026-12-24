"""Factor eager leaf cutoff and settled binary joins in the #74 single-reader tree."""
from scope_equality import sub
import reduction_roots as roots

clients = ['reduction', 'direct', 'fixednamed', 'single', 'cutoff', 'observed',
           'combined', 'settled', 'indexed', 'treepeer', 'peer']
trials = {'cutoff', 'observed', 'combined'}


def extend(plans):
    roots.extend(plans)
    for method in trials:
        plans[method] = plans['single']


# There is exactly one private leaf per input. Defer its force until put
# returns so it sees the new cell and runs outside the signaling stack.
# The editor has no other mutation path. No edit occurs during evaluation.
stop = """if edge.source != nowhere then (
                  if edge.source.name == private_label && not forces_only then (
                    if !pending_leaf != nowhere then fail "shared leaf input";
                    pending_leaf := edge.source
                  ) else push_signal edge.source)"""
flush = """let edit (i,v) =
    put sources.(i) v;
    let s = !pending_leaf in
    if s != nowhere then (
      pending_leaf := nowhere;
      let t = thunk_of s in
      let old = Option.get t.result in
      let fresh = force_slot s t in
      if !counting then st.forces <- st.forces + 1;
      if not (same_value old fresh) then signal s None no_id)
  in"""


# Only private, pure binary sums have a two-edge trace. Both children
# must be settled even if the first changed. A clean edge already carries
# its observation. A dirty edge is forced once and updated in place.
joins = """if s.name == private_label && Array.length trace = 2 then (
    let changed = ref false in
    let child (edge : edge) : int =
      match edge.action with
      | Forced (old, []) ->
          if not edge.signaled then Obj.obj old
          else (
            if !counting then (
              st.repair_checks <- st.repair_checks + 1;
              st.forces <- st.forces + 1);
            let v = force_inner edge [] edge.target (thunk_of edge.target) in
            if not (same_value old v) then (
              changed := true;
              edge.action <- Forced (v, []));
            if edge.signaled then set_signaled edge false;
            Obj.obj v)
      | _ -> fail "expected private child force"
    in
    let x = child trace.(0) in
    let y = child trace.(1) in
    let t = thunk_of s in
    if !changed then (
      let v = Obj.repr (x + y) in
      if !counting then st.reevaluations <- st.reevaluations + 1;
      !e.meta <- !e.meta + 1;
      t.result_meta <- !e.meta;
      t.result <- Some v;
      if demand.live then (
        demand.action <- Forced (v, []);
        demand.signaled <- false);
      v
    ) else (
      if !counting then (
        st.aligned_repairs <- st.aligned_repairs + 1;
        st.reuses <- st.reuses + 1);
      Option.get t.result)
  ) else if repair_trace trace 0 then begin"""


def instrument(method, s):
    if method not in trials:
        return roots.instrument(method, s)
    s = roots.instrument('single', s)
    if method in ('cutoff', 'combined'):
        s = sub(s, 'let signal (target : slot)',
                'let pending_leaf = ref nowhere\nlet signal (target : slot)')
        s = sub(s, 'if edge.source != nowhere then push_signal edge.source', stop)
        s = sub(s, 'let edit (i,v) = put sources.(i) v in', flush)
    if method in ('observed', 'combined'):
        s = sub(s, 'if repair_trace trace 0 then begin', joins)
    return s


def verify(counts, seed):
    base = counts['single', seed]
    direct = counts['direct', seed]
    assert direct[1:] == base[1:] == counts['fixednamed', seed][1:]
    for method in trials:
        rows = counts[method, seed]
        assert rows[0] == base[0]
        for step, (row, ref) in enumerate(zip(rows[1:], base[1:]), 1):
            # Same writes, reads, misses and reevaluations. Force counts
            # include eager leaf demands and explicit dirty-child demands.
            assert row[:2] == ref[:2] and row[3:5] == ref[3:5], (method, step)
            if method == 'observed' or step % 8 == 0:
                assert row[5] == ref[5]
            else:
                assert row[5] == row[8] == row[0] == row[4]
