"""Matched private FIFO reductions. Only source and boundary operations differ."""
from scope_equality import sub
import reduction_inputs

rates = (0, 1, 10, 50, 100)
pairs = {f'a{p}': f'i{p}peer' for p in rates}
clients = [m for pair in pairs.items() for m in pair] + ['treepeer']

# The same evenly spaced indices in each implementation. Use a running
# remainder so even 32-bit targets avoid large products. Include index zero.
selection = """let count = n * RATE / 100 in
  let select f =
    if count > 0 then (
      let acc = ref (n-count) in
      for i=0 to n-1 do
        acc := !acc + count;
        if !acc >= n then (acc := !acc - n; f i)
      done)
  in
  """

adapton = """let sources = Inputs.create ~packed:true initial in
  select (fun i -> ignore (slot_find (Symbol.nat (i+1))));
  if testing then assert (ST.length !g.slots = count);
  let read_input = Inputs.read sources and write_input = Inputs.write sources in"""

incremental = """let raw = Array.copy initial in
  let vars = Array.make n None in
  select (fun i -> vars.(i) <- Some (I.Var.create raw.(i)));
  let read_input i = match vars.(i) with
    | None -> raw.(i)
    | Some x -> I.Var.latest_value x in
  let write_input i v = match vars.(i) with
    | None -> raw.(i) <- v
    | Some x -> I.Var.set x v in"""

boundary = """let outputs = Array.init first (fun i -> I.Var.create value.(first+i)) in
  let roots = Array.init rows (fun r ->
    I.observe (I.map2 (I.Var.watch outputs.(2*r))
                      (I.Var.watch outputs.(2*r+1)) ~f:(+))) in
  """

demand = """let ask out =
    if !len > 0 then (flush (); len := 0);
    I.stabilize ();
    Array.iteri (fun r h -> out.(r) <- I.Observer.value_exn h) roots
  in
  if testing then (
    probe := (fun () ->
      let actual = Array.fold_left (fun c -> function
        | Some _ -> c+1 | None -> c) 0 vars in
      assert (actual = count);
      let watched = Option.map (fun x -> I.observe (I.Var.watch x)) vars.(0) in
      let out = Array.make rows 0 in
      let old = read_input 0 in
      ask out;
      let before = out.(0) in
      let check x =
        ask out;
        assert (out.(0) = before + quantize x - quantize old);
        Option.iter (fun h -> assert (I.Observer.value_exn h = x)) watched
      in
      let v = old lxor 2 in
      edit (0,v); check v;
      edit (0,old); check old;
      edit (0,v); edit (0,old); check old;
      for j=first to 2*n-1 do
        assert (not (dirty j));
        assert (value.(j) = (if j<n then join j else leaf (j-n)))
      done));
  edit,ask

"""


def generate(method, writes, base):
    if method == 'treepeer':
        return base(method, writes)
    peer = method.endswith('peer')
    rate = int(method[1:-4] if peer else method[1:])
    assert rate in rates
    s = reduction_inputs.generate('packed', writes, base)
    s = s.replace('Inputs.read sources i', 'read_input i')
    s = sub(s, 'Inputs.read sources 0', 'read_input 0')
    s = sub(s, 'Inputs.write sources i v', 'write_input i v')
    s = sub(s, 'let sources = Inputs.create ~packed:true initial in',
            selection.replace('RATE', str(rate)) + (incremental if peer else adapton))
    if not peer:
        return s
    s = sub(s, 'let adapton () =', 'module I = Incremental.Make ()\nlet incremental () =')
    s = sub(s, 'let edit,ask = adapton ()', 'let edit,ask = incremental ()')
    s = sub(s, '  if testing then check_inputs true;\n', '')
    start = s.index('let outputs = Array.init first')
    s = s[:start] + boundary + s[s.index('let marked = Bytes.make', start):]
    s = sub(s, 'put outputs.(j-first) value.(j)', 'I.Var.set outputs.(j-first) value.(j)')
    start = s.index('flush_leaves := (fun () -> if !len')
    return s[:start] + demand + s[s.index('let () =\n  let enabled', start):]
