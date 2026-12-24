"""Graph-scoped integer input blocks in the isolated #78 trial engine."""
from scope_equality import sub, folder
import reduction_opening as opening

clients = ['resolved', 'checked', 'packed', 'promoted', 'treepeer']

lookup = """let slot_find id =
  match !g.bank, id.Symbol.kind with
  | Some b, Symbol.Nat k when k > 0 && k <= Array.length b.cells ->
      let i = k-1 in
      let s = b.cells.(i) in
      if s != nowhere then s
      else (
        (* The logical node was counted at bulk installation. No second
           put, meta tick or notification on representation change. *)
        let s = { name = id; node = N_cell (Obj.repr b.raw.(i));
                  readers = [||]; nreaders = 0; active = false; dead = 0 } in
        ST.add !g.slots s;
        b.cells.(i) <- s;
        s)
  | _ -> ST.find !g.slots id"""


def generate(method, writes, base):
    if method in ('resolved', 'treepeer'):
        return opening.generate(method, writes, base)
    s = opening.generate('resolved', writes, base)
    s = sub(s, 'type graph = {', '''type input_bank = {
  owner : unit ref;
  raw : int array;
  cells : slot array;
}

type graph = {
  mutable bank : input_bank option;''')
    s = sub(s, '{ slots = ST.create 4096;', '{ bank = None; slots = ST.create 4096;')
    s = sub(s, 'let slot_find id = ST.find !g.slots id', lookup)
    s = sub(s, '  ({ slots; nodes = gr.nodes;', '''  let bank = Option.map (fun b ->
    { b with raw = Array.copy b.raw; cells = Array.map slot b.cells }) gr.bank in
  ({ bank; slots; nodes = gr.nodes;''')
    code = (folder/'reduction_inputs.ml').read_text()
    s = sub(s, 'end\nopen Trial', code + '\nend\nopen Trial')
    packed = 'false' if method == 'checked' else 'true'
    setup = f'let sources = Inputs.create ~packed:{packed} initial in'
    if method == 'promoted':
        setup += '\n  for i=1 to n do ignore (slot_find (Symbol.nat i)) done;'
    s = sub(s, opening.reserve + opening.resolved + opening.install +
            'let sources = Array.mapi register initial in', setup)
    s = sub(s, 'assert (ST.length !g.slots = n+3*rows);',
            'assert (fst (graph_size ()) = n+3*rows);')
    s = sub(s, 'assert (slot_find id == sources.(i));',
            'let named = slot_find id in assert (named == (Option.get !g.bank).cells.(i));')
    s = s.replace('read_input sources.(i)', 'Inputs.read sources i')
    s = sub(s, 'read_input sources.(0)', 'Inputs.read sources 0')
    s = sub(s, 'write_input sources.(i) v', 'Inputs.write sources i v')
    return sub(s, '  set_mode (if testing', f'  if testing then check_inputs {packed};\n  set_mode (if testing')
