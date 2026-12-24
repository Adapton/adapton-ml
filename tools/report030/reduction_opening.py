"""Measure opening phases in #77's fixed FIFO tree. No library changes."""
from scope_equality import sub

clients = ['upward', 'reserve', 'resolved', 'fresh', 'fused', 'treepeer']

# These trials always start with an empty graph in the default namespace.
# Include the ordinary boundary cells and public roots in the estimate.
reserve = """assert (observing () && !e.space = None && ST.length !g.slots = 0);
  g := { slots = ST.create (n+3*rows); nodes = 0; edges = 0 };
  """

# A slot never escapes its original session. Only the editor and the
# private leaf kernel access it directly. Reads in thunks use ordinary get.
resolved = """let read_input (s : slot) : int =
    !e.meta <- !e.meta + 1;
    if !counting then st.gets <- st.gets + 1;
    match s.node with N_cell v -> Obj.obj v | _ -> fail "expected an input cell"
  in
  let write_input (s : slot) v =
    ignore (install_slot ~poke:false s.name (N_cell (Obj.repr v)) s);
    if !counting then st.puts <- st.puts + 1
  in
  """

install = """let register i v =
    let s = install ~poke:false (Symbol.nat (i+1)) (N_cell (Obj.repr v)) in
    if !counting then st.puts <- st.puts + 1;
    s
  in
  """

# Generated IDs 1..n are injective. Skip the unsuccessful lookup only
# under that guarantee. Keep named lookup and ordinary readers operational.
fresh = """let register i v =
    let s = { name = Symbol.nat (i+1); node = N_cell (Obj.repr v);
              readers = [||]; nreaders = 0; active = false; dead = 0 } in
    ST.add !g.slots s;
    !g.nodes <- !g.nodes + 1;
    !e.meta <- !e.meta + 1;
    if !counting then st.puts <- st.puts + 1;
    s
  in
  """

fused = """let value = Array.make (2*n) 0 in
  let sources = Array.mapi (fun i v ->
    let s = register i v in
    let j = n+i in
    value.(j) <- weight (i mod width) * quantize v;
    if i land 1 = 1 then value.(j/2) <- value.(j-1) + value.(j);
    s) initial in"""

# Check every installed name outside timing, plus a public observer of the
# first source that must be signaled even when the editor uses a direct slot.
audit = """assert (ST.length !g.slots = n+3*rows);
      for i=0 to n-1 do
        let id = Symbol.nat (i+1) in
        assert (slot_find id == SLOT);
        assert (get (cell_at id) = READ)
      done;
      let input () : int = get (cell_at (Symbol.nat 1)) in
      let watch = thunk (Symbol.text "input-reader") input () in
      let check_input x = assert (force watch = x) in
      """


def generate(method, writes, base):
    if method == 'treepeer':
        return base(method, writes)
    s = base('upward', writes)
    direct = method in ('resolved', 'fresh', 'fused')
    setup = '' if method == 'upward' else reserve
    make = 'let sources = Array.mapi (fun i v -> cell (Symbol.nat (i+1)) v) initial in'
    allocate = 'let value = Array.make (2*n) 0 in'
    leaves = 'for i=0 to n-1 do value.(n+i) <- leaf i done;'
    joins = 'for j=n-1 downto first do value.(j) <- join j done;'
    init = make
    if direct:
        s = sub(s, 'let install ~poke id node =', 'let install_slot ~poke id node (s : slot) =')
        s = sub(s, '  let s = slot_of id in\n', '')
        marker = 'let put_node ?(poke = false)'
        s = sub(s, marker, 'let install ~poke id node = install_slot ~poke id node (slot_of id)\n\n' + marker)
        setup += resolved + (install if method == 'resolved' else fresh)
        init = 'let sources = Array.mapi register initial in'
        s = sub(s, 'put sources.(i) v', 'write_input sources.(i) v')
        s = sub(s, 'get sources.(i)', 'read_input sources.(i)')
        s = sub(s, 'get sources.(0)', 'read_input sources.(0)')
    if method == 'fused':
        init = fused
        s = sub(s, allocate, '')
        s = sub(s, leaves, '')
        s = sub(s, joins, joins.replace('j=n-1', 'j=n/2-1'))
    else:
        s = sub(s, leaves, leaves + '\n  phase.(1) <- now ();')
    # In the fused client the first phase includes leaves and pair sums.
    s = sub(s, make, setup + init + '\n  phase.(0) <- now ();' +
            (' phase.(1) <- phase.(0);' if method == 'fused' else ''))
    s = sub(s, 'let adapton () =', 'let phase = Array.make 3 0.\nlet adapton () =')
    s = sub(s, '  let outputs = Array.init first', '  phase.(2) <- now ();\n  let outputs = Array.init first')
    s = sub(s, 'let lookup () : int', audit.replace('SLOT', 'sources.(i)' if direct else
            'slot_find (cell_name sources.(i))').replace('READ', ('read_input' if direct else 'get') +
            ' sources.(i)') + 'let lookup () : int')
    s = sub(s, 'check before;\n      let v =', 'check before; check_input old;\n      let v =')
    s = sub(s, 'edit (0,v);\n      check (before', 'edit (0,v); check_input v;\n      check (before')
    s = sub(s, 'edit (0,old); check before;\n      for j=', 'edit (0,old); check before; check_input old;\n      for j=')
    # Append three cumulative opening marks to the timing output only.
    return sub(s, 'else publish (String.concat', '''else
    let marks = Array.map (fun t -> 1e6 *. (t -. start)) phase in
    let times = Array.append times marks in
    publish (String.concat''')
