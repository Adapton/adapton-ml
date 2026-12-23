"""Compare per-thunk signaled masks with ordinary Fixed edge references."""
from scope_links import main, sub, variant as links

methods = ['fixed', 'maintain', 'mask', 'skip', 'peer', 'typedpeer']

# A child changes an input that its parent has already checked. The
# child's result stays unit. The parent must revisit its earlier read.
regression = """
let () =
  if testing then (
    set_mode Performance;
    let src = cell (Symbol.nat 1) 0 and before = cell (Symbol.nat 2) 0 in
    let child = thunk (Symbol.nat 3) (fun () -> put before (get src)) () in
    let parent = thunk (Symbol.nat 4) (fun () ->
      let answer = get before in
      force child; answer) () in
    assert (force parent = 0);
    for i=1 to 4 do
      poke src i;
      assert (force parent = i);
      assert (force parent = i)
    done;
    poke src 5; poke src 4;
    assert (force parent = 4);
    reset_stats ())
"""

helpers = """
let set_bit (x:edge) b =
  match x.source.node with
  | N_thunk t ->
      t.signaled_bits <- (if b then t.signaled_bits lor x.bit
                          else t.signaled_bits land (lnot x.bit))
  | _ -> fail "expected a fixed thunk owner"

let check_bits t =
  let expected = ref 0 in
  Array.iteri (fun i (x:edge) ->
    assert (x.bit = 1 lsl i);
    if x.live && x.signaled then expected := !expected lor x.bit) t.trace;
  assert (!expected = t.signaled_bits)

let has_signals t =
  if !counting then check_bits t;
  t.signaled_bits <> 0
"""

# The full trace has at most five edges in this client. Always consult
# the *current* mask after a recursive repair. Revisit an earlier signal
# only after finishing the suffix, just as Fixed does.
skip = """
  if !counting then check_bits owner;
  let bits = owner.signaled_bits in
  if bits = 0 then true else
  let suffix = bits land (-1 lsl i) in
  if suffix = 0 then repair_trace owner trace 0 else
  let i = match suffix land (-suffix) with
    | 1 -> 0 | 2 -> 1 | 4 -> 2 | 8 -> 3 | 16 -> 4
    | _ -> fail "fixed scope bit" in
"""


def variant(method):
    if method.endswith('peer'):
        return links(method)
    s = links('fixed')
    s = sub(s, 'let n,k,seed,width =', regression+'\nlet n,k,seed,width =')
    if method == 'fixed':
        return s
    s = sub(s, 'type edge = {','type edge = {\n  bit : int;')
    s = sub(s, 'and thunk_node = {','and thunk_node = {\n  mutable signaled_bits : int;')
    s = sub(s, '    id = 0;\n    source = nowhere;', '    bit = 0;\n    id = 0;\n    source = nowhere;')
    s = sub(s, '      id;\n      source;', '''      bit = (match en.stack with
        | f::_ -> let i = !trace_len - f.fstart in
                  if i>=5 then fail "fixed scope capacity"; 1 lsl i
        | [] -> fail "expected a fixed thunk");
      id;
      source;''')
    s = s.replace('N_thunk { body;', 'N_thunk { signaled_bits=0; body;')
    s = s.replace('N_thunk {body;', 'N_thunk {signaled_bits=0; body;')
    s = sub(s,'let remove_edge (x : edge)',helpers+'\nlet remove_edge (x : edge)')
    s = sub(s,'    x.action <- gone;', '    if x.signaled then set_bit x false;\n    x.action <- gone;')
    s = sub(s,'    x.signaled <- b;', '    x.signaled <- b; set_bit x b;')
    s = sub(s,'        demand.signaled <- false','''        if demand.signaled then set_bit demand false;
        demand.signaled <- false''')
    # All old edges become pending together. Fixed replay reactivates
    # each edge unsignaled. Do not clear the mask again at completion.
    s = sub(s,'      Array.iter pend t.trace;', '''      t.signaled_bits <- 0;
      Array.iter pend t.trace;''')
    s = sub(s,'      verify gold (inspect ());','''      verify gold (inspect ());
      ST.iter (fun (s:slot) -> match s.node with
        | N_thunk t -> check_bits t | _ -> ()) !g.slots;''')
    if method == 'maintain':
        return s
    s = s.replace('any_signaled t.trace','has_signals t')
    s = sub(s,'if any_signaled trace then set_signaled demand true;',
            'if has_signals t then set_signaled demand true;')
    s = sub(s,'repair s nid demand t.trace','repair s nid demand t')
    s = sub(s,'(demand : edge) trace : value =\n  if repair_trace trace 0',
            '(demand : edge) owner : value =\n  let trace = owner.trace in\n  if repair_trace trace 0')
    s = s.replace('repair_trace trace','repair_trace owner trace')
    s = sub(s,'not (any_signaled trace)','not (has_signals owner)')
    if method == 'skip':
        i = s.index('  if i = Array.length trace then',s.index('and repair_trace owner'))
        j = s.index('    let (edge : edge) = trace.(i)',i)
        s = s[:i]+skip+s[j:]
    return s


if __name__ == '__main__':
    import sys
    main(int(sys.argv[1]),sys.argv[2],sys.argv[3],methods,variant,True)
