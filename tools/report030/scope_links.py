"""Specialize the fixed scope region in a disposable copy of the engine."""
from scope_equality import folder, main, sub, variant as equality

methods = ['stock', 'bound', 'fixed', 'direct', 'peer', 'typedpeer']

# This trace always has the same targets and order. The opening uses the
# ordinary builder. On replay each operation reactivates its own edge.
reuse = """
  | f :: _ when Array.length f.old <> 0 ->
      if f.opos >= Array.length f.old then fail "extra fixed access";
      let x = f.old.(f.opos) in
      if x.target != target || x.hist != pending_hist then fail "fixed target";
      f.opos <- f.opos + 1;
      x.live <- true;
      x.hist <- no_hist;
      x.action <- action;
      x.signaled <- false;
      !g.edges <- !g.edges + 1;
      target.dead <- target.dead - 1;
      x
"""

# One possible downstream Get, possibly alongside a Put by this writer.
# Every child has at most one parent. A pending parent edge is not live.
signal = """
let signal target fresh from =
  if !e.history_on then generic_signal target fresh from else
  let rec walk first (s:slot) =
    let next = ref nowhere in
    for i=0 to s.nreaders-1 do
      let x = s.readers.(i) in
      if x.live then begin
        if !counting then st.readers_scanned <- st.readers_scanned + 1;
        if not x.signaled then begin
          let changed = match x.action with
            | Get (seen,[]) when first ->
                (match fresh with Some v -> not (same_value seen v) | None -> true)
            | Put a when first -> not (alloc_same a s.node)
            | Forced _ | Forcing _ when not first -> true
            | _ -> fail "unexpected fixed reader" in
          if changed then (
            if !next != nowhere then fail "fixed fanout";
            set_signaled x true;
            next := x.source)
        end
      end
    done;
    if !next != nowhere then walk false !next
  in walk true target
"""

bindings = """
(* The handles live for one fixed run. Reject graph or space replacement. *)
let bind id = (!g, !e.space, slot_of id)
let target (graph,space,s) : slot =
  if graph != !g || space != !e.space then fail "stale fixed connection";
  s
let read handle =
  let s = target handle in
  !e.meta <- !e.meta+1;
  let v = match s.node with N_cell v -> v | _ -> fail "fixed read" in
  ignore (new_edge s !e.meta (Get (v,[])));
  if !counting then st.gets <- st.gets+1;
  Obj.obj v
let write poke handle v =
  let s = target handle in
  ignore (install_at s ~poke s.name (N_cell (Obj.repr v)));
  if not poke && !counting then st.puts <- st.puts+1
let demand_done handle proj =
  let s = target handle in
  let v = force_inner detached proj s (thunk_of s) in
  if !counting then st.forces <- st.forces+1;
  match Proj.apply proj v with
  | Some x when x == Obj.repr () -> ()
  | _ -> fail "fixed completion"
"""


def variant(method):
    if method.endswith('peer'):
        return equality(method)
    s = equality('both')
    code = (folder.parents[1]/'src/engine.ml').read_text()
    if method != 'stock':
        code = sub(code, 'let install ~poke id node =', 'let install_at (s:slot) ~poke id node =')
        code = sub(code, '  let s = slot_of id in\n  let existed, same =', '  let existed, same =')
        code = sub(code, 'let put_node ?', '''let install ~poke id node = install_at (slot_of id) ~poke id node
let put_node ?''')
        code += bindings
        s = sub(s, '  let handles = Array.make m None in', '''  let src = Array.map (fun c -> bind (cell_name c)) src in
  let env = Array.map (fun c -> bind (cell_name c)) env in
  let handles = Array.make m None in''')
        s = sub(s, 'put env.(0)', 'write false env.(0)')
        s = sub(s, 'put env.(j+1)', 'write false env.(j+1)')
        s = sub(s, 'poke src.(j)', 'write true src.(j)')
        s = sub(s, 'get src.(j)', 'read src.(j)')
        s = sub(s, 'get env.(j)', 'read env.(j)')
        s = sub(s, 'force_at t done_field', 'demand_done t done_field')
        s = sub(s, '    Some t in\n  let root', '    Some (bind (thunk_name t)) in\n  let root')
    if method in ('fixed','direct'):
        start = code.index('  | f :: _ when f.opos < Array.length f.old ->')
        end = code.index('  | _ -> fresh_edge',start)
        code = code[:start]+reuse+code[end:]
        code = sub(code, 'let trace = finish_trace f in', '''let trace =
        if Array.length f.old = 0 then finish_trace f
        else if f.opos = Array.length f.old && !trace_len = f.fstart then f.old
        else fail "missing fixed access" in''')
    if method == 'direct':
        code = sub(code, 'let signal (target', 'let generic_signal (target')
        code = sub(code, '(* (history mode) Nominal', signal+'\n(* (history mode) Nominal')
    s = sub(s, 'open Adapton', 'open Adapton\nmodule Trial = struct\n'+code+'\nend\nopen Trial')
    s = sub(s, 'set_mode Timing;', '''set_mode (if testing then Performance else Timing);
  let counts = Buffer.create 64 in''')
    s = sub(s, '      verify gold (inspect ());', '''      verify gold (inspect ());
      let c = stats () in
      Printf.bprintf counts "%d,%d,%d,%d,%d,%d,%d,%d,%d,%d,%d;"
        c.puts c.gets c.forces c.misses c.reevaluations c.edge_signals
        c.edge_alignments c.aligned_repairs c.repair_checks c.readers_scanned c.reuses;
      reset_stats ();''')
    return sub(s, 'publish (Buffer.contents b)', 'publish (Buffer.contents b ^ "#" ^ Buffer.contents counts)')


if __name__ == '__main__':
    import sys
    main(int(sys.argv[1]),sys.argv[2],sys.argv[3],methods,variant,True)
