"""Run the Report 33 specialization question on the existing wide row edits."""
import sys
from reductions import main, variant as fixed, folder, sub

clients = ['loop', 'reduction', 'up', 'direct', 'tree', 'settled', 'indexed', 'treepeer', 'peer']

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
    Postorder.reduce ~name:(Symbol.nat (2*n+1+r)) ~empty:0 ~leaf ~combine:(+) items) in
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


plans['reduction'] = plans['loop'].replace('Postorder.reduce', 'Reduction.make').replace('Loop.run', 'Reduction.run')


def variant(method):
    if method not in plans:
        return fixed(method)
    s = (folder/'wide.ml').read_text()
    baseline = ''
    if method == 'loop':
        old = (folder/'reduction_baseline/postorder.ml').read_text()
        baseline = 'module Postorder = struct\n' + old + '\nend\n'
    # Keep the exact edit generator, independent oracle and count format.
    s = (baseline + 'open Adapton\nlet testing = args.(1)="check"\n' +
         s[:s.index('let adapton ()')] + common + plans[method] +
         s[s.index('let () =\n  let enabled'):])
    s = sub(s, 'if args.(5)="peer" then incremental () else adapton ()', 'adapton ()')
    # Different dependency layouts have different signal and rerun counts.
    return s[:s.index('        if i>0 then (\n          assert (c.edge_signals')] + s[s.index('        Printf.bprintf counts'):]


# Collect outside the timing process. Retain the same inputs, edit schedule,
# editor, demand closure and last answers at the two graph checkpoints.
def space_source(method, web):
    s = variant(method)
    s = s[:s.index('let () =\n  let enabled')]
    factory = 'incremental' if method.endswith('peer') else 'adapton'
    s += """
let () = set_mode Timing
let answers = Array.make rows 0
let open_graph () =
  let edit, ask = FACTORY () in
  ask answers;
  let repair () =
    Array.iter (fun batch -> Array.iter edit batch; ask answers) edits
  in
  repair
""".replace('FACTORY', factory)
    if web:
        return s + """
let register name f =
  J.Unsafe.set J.Unsafe.global name (J.wrap_callback (fun _ -> f ()))
let () =
  J.Unsafe.set J.Unsafe.global "held" (initial, edits, answers);
  register "openGraph" (fun () -> register "repairGraph" (open_graph ()))
"""
    return s + """
let live () =
  Gc.full_major ();
  (Gc.stat ()).live_words * (Sys.word_size / 8)
let () =
  let base = live () in
  let repair = open_graph () in
  let first = live () in
  repair ();
  let last = live () in
  ignore (Sys.opaque_identity (initial, edits, answers, repair));
  Printf.printf "%d %d %d\\n" base first last
"""


def measure_space(width, k):
    import json
    import shutil
    import subprocess as sp
    from browser import browser, native, root, directory, sync_playwright
    from prefix_space import web

    work = root / directory
    work.mkdir(exist_ok=True)
    paths, rules = {}, []
    for env, prefix, mode, lib in [('chrome', browser, 'js', 'js_of_ocaml'),
                                   ('native', native, 'exe', 'mtime.clock.os')]:
        for method in clients:
            name = 'heap' + env + method
            paths[env, method] = directory / (name + ('.bc.js' if mode == 'js' else '.exe'))
            (work / (name + '.ml')).write_text(prefix + space_source(method, mode == 'js'))
            rules.append(f'(executable (name {name}) (modules {name}) (modes {mode}) (libraries adapton incremental {lib}))')
    (work/'dune').write_text('\n'.join(rules))
    sp.run(['dune', 'build', '--profile', 'release', *paths.values()], cwd=root, check=True)
    build = root / '_build/default'
    with sync_playwright() as pw:
        chrome = pw.chromium.launch(executable_path=shutil.which('google-chrome'))
        for method in clients:
            script = (build / paths['chrome', method]).read_text()
            for seed in (17, 42, 73):
                args = ['heap', str(width), str(k), str(seed),
                        'peer' if method.endswith('peer') else 'adapton']
                native_bytes = sp.check_output([build / paths['native', method], *args])
                for env, samples in [('native', list(map(int, native_bytes.split()))),
                                     ('chrome', web(chrome, script, args))]:
                    print('HEAP', json.dumps([width, k, seed, env, method, *samples]))
        chrome.close()


if __name__ == '__main__':
    construction = sys.argv[1:2] == ['--construction']
    roots = sys.argv[1:2] in (['--roots'], ['--repair'])
    if roots:
        if sys.argv[1] == '--repair':
            import reduction_repair as reduction_roots
        else:
            import reduction_roots
        clients = reduction_roots.clients
        reduction_roots.extend(plans)
        original = variant

        def variant(method):
            return reduction_roots.instrument(method, original(method))

        del sys.argv[1]
    if construction:
        import reduction_cost
        clients = reduction_cost.clients
        reduction_cost.extend(plans)
        del sys.argv[1]
    if sys.argv[1:] == ['summary']:
        import json
        from statistics import median
        times, repairs, heap, counts = {}, {}, {}, {}
        for line in sys.stdin:
            if line.startswith('COUNTS '):
                w, k, seed, method, series = json.loads(line[7:])
                counts[method, seed] = series
            if line.startswith('HEAP '):
                w, k, seed, env, method, base, first, last = json.loads(line[5:])
                # V8 can discard startup data after the baseline sample.
                # Use total post-GC heap for both runtimes.
                heap[env, method, seed] = last
            if line.startswith('TRACE '):
                w, k, seed, rep, env, method, trace, *_ = json.loads(line[6:])
                times.setdefault((env, method, seed), []).append(trace[-1])
                repairs.setdefault((env, method, seed), []).append(trace[-1] - trace[0])
        for seed in (17, 42, 73):
            assert counts['direct', seed] == counts['reduction', seed]
            if roots:
                reduction_roots.verify(counts, seed)
            if construction:
                reduction_cost.verify(counts, seed)
        for env in ('chrome', 'native'):
            for method in clients:
                samples = [times[env, method, seed] for seed in (17, 42, 73)]
                assert all(len(xs) == len(clients) for xs in samples)
                live = median(heap[env, method, seed] for seed in (17, 42, 73))
                repair = median(median(repairs[env, method, seed]) for seed in (17, 42, 73))
                print('FINAL_HEAP_MB', env, method, live / 1e6)
                print('REPAIR_MS', env, method, repair / 1000)
                print('ENDPOINT_MS', env, method, median(map(median, samples)) / 1000)
    else:
        width, k = map(int, sys.argv[1:])
        main(width, k, clients, variant)
        measure_space(width, k)
