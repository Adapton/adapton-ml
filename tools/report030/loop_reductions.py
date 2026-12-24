"""Run the Report 33 specialization question on the existing wide row edits."""
import sys
from reductions import main, variant as fixed, folder, sub

clients = ['loop', 'up', 'direct', 'tree', 'settled', 'indexed']

common = """
let adapton () =
  let sources = Array.mapi (fun i v -> cell (Symbol.nat (i+1)) v) initial in
  let edit (i,v) = put sources.(i) v in
  let leaf (i,s) = weight (i mod width) * quantize (get s) in
"""

plans = {
    'loop': """
  let roots = Array.init rows (fun r ->
    let items = Array.init width (fun j ->
      let i = r*width+j in Symbol.nat (n+i+1), (i,sources.(i))) in
    Loop.reduce ~name:(Symbol.nat (2*n+1+r)) ~empty:0 ~leaf ~combine:(+) items) in
  edit, (fun out -> Array.iteri (fun r root -> out.(r) <- Loop.run root) roots)
""",
    'direct': """
  let join (l,r) = let x = force l in let y = force r in x+y in
  let rec build lo hi =
    if hi-lo=1 then thunk (Symbol.nat (n+1+lo)) leaf (lo,sources.(lo))
    else
      let mid = (lo+hi)/2 in
      let l = build lo mid in
      let r = build mid hi in
      thunk (Symbol.nat (2*n+mid)) join (l,r) in
  let roots = Array.init rows (fun r -> build (r*width) ((r+1)*width)) in
  edit, (fun out -> Array.iteri (fun r root -> out.(r) <- force root) roots)
""",
    'up': """
  let open Level_tree in
  let rec build lo hi =
    if hi-lo=1 then leaf_of (Symbol.nat (n+1+lo)) (lo,sources.(lo))
    else
      let mid = (lo+hi)/2 in
      let left = build lo mid in
      let right = build mid hi in
      let symbol = Symbol.nat (2*n+mid) in
      cell (Symbol.tag symbol "gap") (Binary {symbol; level=hi-lo; left; right}) in
  let roots = Array.init rows (fun r -> build (r*width) ((r+1)*width)) in
  let element _ x = leaf x and binary _ x y = x+y in
  edit, (fun out -> Array.iteri (fun r root ->
    out.(r) <- reduce_up (get root) 0 element binary) roots)
"""
}


def variant(method):
    if method not in plans:
        return fixed(method)
    s = (folder/'wide.ml').read_text()
    # Keep the exact edit generator, independent oracle and count format.
    s = ('open Adapton\nlet testing = args.(1)="check"\n' +
         s[:s.index('let adapton ()')] + common + plans[method] +
         s[s.index('let () =\n  let enabled'):])
    s = sub(s, 'if args.(5)="peer" then incremental () else adapton ()', 'adapton ()')
    # Different dependency layouts have different signal and rerun counts.
    return s[:s.index('        if i>0 then (\n          assert (c.edge_signals')] + s[s.index('        Printf.bprintf counts'):]


if __name__ == '__main__':
    if sys.argv[1:] == ['summary']:
        import json
        from statistics import median
        times = {}
        for line in sys.stdin:
            if line.startswith('TRACE '):
                w, k, seed, rep, env, method, trace, *_ = json.loads(line[6:])
                times.setdefault((env, method, seed), []).append(trace[-1])
        for env in ('chrome', 'native'):
            for method in clients:
                samples = [times[env, method, seed] for seed in (17, 42, 73)]
                assert all(len(xs) == len(clients) for xs in samples)
                print('ENDPOINT_MS', env, method, median(map(median, samples)) / 1000)
    else:
        main(int(sys.argv[1]), int(sys.argv[2]), clients, variant)
