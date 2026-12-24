"""Isolate a private cell-to-leaf link, then specialize the leaf body."""
from reductions import variant as reduction, folder, sub, main

methods = ['settled','indexed','compact','direct','bits','peer']


def variant(method):
    assert method in methods
    s = reduction('indexed' if method=='bits' else
                  'settled' if method in ('compact','direct') else method)
    # Timestamp graph construction separately from first demand for all clients.
    s = sub(s,'  for i=0 to 128 do','''  let built = 1e6 *. (now () -. start) in
  for i=0 to 128 do''')
    s = sub(s,'else publish (String.concat " " (Array.to_list (Array.map (Printf.sprintf "%.0f") times)))',
            '''else publish (String.concat " " (Array.to_list (Array.map (Printf.sprintf "%.0f") times))
                ^ Printf.sprintf "|%.0f" built)''')
    if method in ('settled','indexed','peer'):
        return s
    s = s[:s.index('let adapton () =')] + (folder/'compact.ml').read_text() + s[s.index('  let demand h : int ='):]
    s = sub(s,'  let edit (i,v) = write true sources.(i) v in','')
    s = sub(s,'assert (c.edge_signals=2*rows*k);','assert (c.edge_signals=rows*k);')
    misses = 'rows*k' if method=='compact' else '0'
    s = sub(s,'assert (c.reevaluations=rows*k)',
            f'assert (c.reevaluations=0 && c.misses={misses})')
    if method!='compact':
        s = sub(s,'let settle (x:edge) =','let settle i (x:edge) =')
        s = s.replace('then settle x','then settle i x').replace('(settle t.trace.(i);','(settle i t.trace.(i);')
        s = sub(s,'''          let after = force_inner x [] x.target (thunk_of x.target) in
          (* Reevaluation updates this same edge, including its observation. *)''',
                '''          let after = Obj.repr (leaf sources.(r*width+i)) in
          let child = thunk_of x.target in
          child.result <- Some after;
          child.result_meta <- !e.meta;
          x.action <- Forced (after,[]);''')
    s = sub(s,'  edit,ask\n\nmodule I', '''  let probe () =
    (* Exercise an equal write, equal derived value, repeated writes,
       restoration and a later change on the same connection. *)
    step := 1;
    let check expected =
      let t = thunk_of (target roots.(0)) in
      ignore (reduce 0 roots.(0));
      assert ((Obj.obj (saved t.trace.(0)) : int) = quantize expected) in
    let v = sources.(0).raw in
    edit (0,v); check v;
    edit (0,v lxor 1); check (v lxor 1);
    edit (0,v lxor 2); edit (0,v); check v;
    step := 8; edit (0,v lxor 2); check (v lxor 2);
    edit (0,v); check v;
    step := 0 in
  if testing then after_check := probe;
  edit,ask

module I''')
    s = sub(s,'type input =','let after_check = ref (fun () -> ())\ntype input =')
    s = sub(s,'if testing then publish (Buffer.contents trace ^ "#" ^ Buffer.contents counts)',
            'if testing then (!after_check (); publish (Buffer.contents trace ^ "#" ^ Buffer.contents counts))')
    return s


if __name__ == '__main__':
    import sys
    main(int(sys.argv[1]), int(sys.argv[2]),methods,variant)
