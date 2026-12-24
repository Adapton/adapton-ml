"""Isolate construction costs for the fixed, single-session row workload."""
from scope_equality import folder, sub

clients = ['reduction', 'reuse', 'unique', 'stream', 'direct', 'bound',
           'labelled', 'private', 'settled', 'indexed', 'treepeer', 'peer']


def named(method, plan):
    # Source names are already distinct within each row. The public constructor
    # still checks them in reuse. Only this generator can assume uniqueness.
    reuse = sub(plan, 'Symbol.nat (n+i+1)', 'cell_name sources.(i)')
    if method == 'reuse':
        return reuse
    src = (folder.parents[1]/'src/reduction.ml').read_text()
    src = src[:src.index('    let seen =')] + src[src.index('    let leaves ='):]
    src = src.replace('Engine.', 'Adapton.')
    if method == 'unique':
        call = reuse
    else:
        # Same scoped leaf and join symbols, computed from the source at
        # each index. Avoid the array of (symbol, input) pairs altogether.
        src = sub(src, 'items =\n  let n = Array.length items in',
                  'sources offset n =')
        src = sub(src, 'let s, x = items.(lo) in',
                  'let i = offset + lo in let s, x = cell_name sources.(i), (i, sources.(i)) in')
        src = sub(src, 'fst items.(mid)', 'cell_name sources.(offset + mid)')
        call = reuse[:reuse.index('    let items')] + reuse[reuse.index('    Reduction.make'):]
        call = sub(call, '~combine:(+) items', '~combine:(+) sources (r*width) width')
    return '  let module Trial = struct\n' + src + '\n  end in\n' + call.replace('Reduction.', 'Trial.')


def slots(method, direct):
    # Expose neither a slot nor an unchecked polymorphic force. All nodes in
    # these plans are integer thunks, installed once at top level.
    code = (folder/'reduction_baseline/slots.ml').read_text()
    if method == 'bound':
        code = sub(code, '(* allocate *)', 'if !counting then st.puts <- st.puts + 1; install ~poke:false name node')
    else:
        code = sub(code, '(* allocate *)', '''!e.meta <- !e.meta + 1;
    !g.nodes <- !g.nodes + 1;
    { name; node; readers = [||]; nreaders = 0; active = false; dead = 0 }''')
        if method == 'private':
            code = sub(code, 'let name = Symbol.nat id in', 'let name = nowhere.name in')
    plan = sub(direct, 'thunk (Symbol.nat (n+1+lo))', 'make (n+1+lo)')
    plan = sub(plan, 'thunk (Symbol.nat (2*n+mid))', 'make (2*n+mid)')
    expected = '3*n-rows' if method == 'bound' else 'n'
    return code + sub(plan, '  edit, (fun out', f'''  if testing then (
    assert (ST.length !g.slots = {expected});
    assert (fst (graph_size ()) = 3*n-rows);
    Array.iter (fun s -> assert ((thunk_of s).result = None)) roots);
  edit, (fun out''')


def extend(plans):
    for method in ['reuse', 'unique', 'stream']:
        plans[method] = named(method, plans['reduction'])
    for method in ['bound', 'labelled', 'private']:
        plans[method] = slots(method, plans['direct'])


def verify(counts, seed):
    direct = counts['direct', seed]
    for method in ('reuse', 'unique', 'stream', 'bound', 'labelled', 'private'):
        rows = counts[method, seed]
        if method in ('labelled', 'private'):
            # Only the initial physical installs bypass put. All subsequent
            # puts are ordinary cell edits. Keep every other counter exact.
            assert rows[0][0] == (direct[0][0] + 16) // 3
            assert rows[0][1:] == direct[0][1:] and rows[1:] == direct[1:]
        else:
            assert rows == direct
