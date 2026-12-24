"""Factor root visibility and fixed private traces in the #73 reduction."""
from scope_equality import folder, sub
from scope_links import reuse

clients = ['reduction', 'direct', 'private', 'named', 'fixedprivate',
           'fixednamed', 'single', 'settled', 'indexed', 'treepeer', 'peer']
trials = set(clients[2:7])
anonymous = {'private', 'fixedprivate'}

hidden = """
  let roots = Array.init rows (fun r -> build (r*width) ((r+1)*width)) in
  let slot s = s and read_root = demand in
  if testing then assert (ST.length !g.slots = n);
"""
public = """
  (* Install the actual top join. The input generator has width >= 2. *)
  let id r = Symbol.nat (2*n+1+r) in
  let roots = Array.init rows (fun r ->
    thunk (id r) join (children (r*width) ((r+1)*width))) in
  let slot h = slot_find (thunk_name h) and read_root = force in
  if testing then (
    assert (ST.length !g.slots = n+rows);
    probe := (fun () ->
      let lookup () : int = force (thunk_at (id 0)) in
      let a = thunk (Symbol.text "reader-a") lookup () in
      let b = thunk (Symbol.text "reader-b") lookup () in
      let before = read_root roots.(0) and old = get sources.(0) in
      let check v = assert (force a = v && force b = v && lookup () = v) in
      check before;
      let changed = old lxor 2 in
      edit (0,changed);
      check (before + quantize changed - quantize old);
      edit (0,old);
      check before;
      edit (0,changed); edit (0,old);
      check before));
"""


def extend(plans):
    template = (folder/'reduction_baseline/roots.ml').read_text()
    for method in trials:
        plans[method] = sub(template, '  (* ROOTS *)',
                            hidden if method in anonymous else public)


def engine(method):
    # Generate the same isolated engine for every cell of the 2x2 study.
    src = (folder.parents[1]/'src/engine.ml').read_text()
    src = sub(src, 'let readers_add (s : slot)', '''let private_label = Symbol.text "private-reduction"
let readers_add (s : slot)''')
    if method in ('fixedprivate', 'fixednamed', 'single'):
        marker = '  | f :: _ when f.opos < Array.length f.old ->'
        replay = sub(reuse, 'when Array.length f.old <> 0',
                     'when f.node.name == private_label && Array.length f.old <> 0')
        src = sub(src, marker, replay + marker)
        src = sub(src, 'let trace = finish_trace f in', '''let trace =
        if f.node.name != private_label || Array.length f.old = 0 then finish_trace f
        else if f.opos = Array.length f.old && !trace_len = f.fstart then f.old
        else fail "missing private access" in''')
    if method == 'single':
        # Only private children have one reader. Named roots keep arbitrary
        # fanout, and source cells still take the generic signaling path.
        src = sub(src, '  if s.nreaders = Array.length s.readers then begin',
                  '''  if s.name == private_label then (
    if s.nreaders <> 0 then fail "second private parent";
    s.readers <- [|x|]; s.nreaders <- 1
  ) else begin
  if s.nreaders = Array.length s.readers then begin''')
        src = sub(src, '  s.nreaders <- s.nreaders + 1\n', '  s.nreaders <- s.nreaders + 1\n  end\n')
        src = sub(src, '        for i = 0 to t.nreaders - 1 do', '''        if t.name == private_label then (
          let edge = t.readers.(0) in
          if edge.live then (
            if !counting then st.readers_scanned <- st.readers_scanned + 1;
            if not edge.signaled then (set_signaled edge true; push_signal edge.source))
        ) else for i = 0 to t.nreaders - 1 do''')
    return 'open Adapton\nmodule Trial = struct\n'+src+'\nend\nopen Trial\nlet probe = ref (fun () -> ())\n'


def instrument(method, s):
    if method in ('direct', 'reduction'):
        # Peers and flat plans already load an isolated Trial. Give the
        # stock controls the same runtime footprint and compile their
        # original library code against the isolated engine too.
        prefix = engine(method)
        if method == 'reduction':
            code = (folder.parents[1]/'src/reduction.ml').read_text()
            prefix += 'module Engine = Trial\nmodule Reduction = struct\n'+code+'\nend\n'
        return sub(s, 'open Adapton\n', prefix)
    if method not in trials:
        return s
    s = sub(s, 'open Adapton\n', engine(method))
    # Observers are created only after gathering the matched trace.
    return sub(s, '  if testing then publish', '  if testing then !probe ();\n  if testing then publish')


def verify(counts, seed):
    direct = counts['direct', seed]
    n = (direct[0][0] + 16) // 3
    for method in trials:
        rows = counts[method, seed]
        assert rows[0][0] == n + (0 if method in anonymous else 16)
        assert rows[0][1:] == direct[0][1:] and rows[1:] == direct[1:], method
