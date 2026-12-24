"""Fixed private reduction storage and propagation at 16K through 1M."""
import json
import shutil
from statistics import median
import subprocess as sp
import sys

import reduction_long as previous
from reduction_long import driver, repair, sub, batches

clients = ['both', 'compact', 'upward', 'treepeer']
pairs = {}
seeds = (17, 42, 73)

compact = r"""let adapton () =
  (* Consecutive rows are the subtrees of a single complete binary tree.
     The two children of each named root cross the boundary via cells. *)
  assert (width >= 2 && width land (width-1) = 0);
  let first = rows*2 in
  let sources = Array.mapi (fun i v -> cell (Symbol.nat (i+1)) v) initial in
  let value = Array.make (2*n) 0 in
  let leaf i = weight (i mod width) * quantize (get sources.(i)) in
  let join j = value.(2*j) + value.(2*j+1) in
  for i=0 to n-1 do value.(n+i) <- leaf i done;
  for j=n-1 downto first do value.(j) <- join j done;
  let outputs = Array.init first (fun i ->
      cell (Symbol.nat (n+i+1)) value.(first+i)) in
  let id r = Symbol.nat (2*n+1+r) in
  let read r =
    let a = get outputs.(2*r) in
    a + get outputs.(2*r+1)
  in
  let roots = Array.init rows (fun r -> thunk (id r) read r) in
  let marked = Bytes.make (2*n) '\000' in
  let dirty j = Bytes.get marked j <> '\000' in
  let mark j = Bytes.set marked j '\001' in
  let clean j = Bytes.set marked j '\000' in
  let work = ref (Array.make 64 0) and len = ref 0 in
  let enqueue j =
    if not (dirty j) then (
      mark j;
      if !len = Array.length !work then (
        let a = Array.make (2 * !len) 0 in
        Array.blit !work 0 a 0 !len;
        work := a);
      !work.(!len) <- j;
      incr len)
  in
  let edit (i,v) = put sources.(i) v; enqueue (n+i) in
  let publish j = put outputs.(j-first) value.(j) in
  (* PROPAGATION *)
  flush_leaves := (fun () -> if !len > 0 then (flush (); len := 0));
  if testing then (
    probe := (fun () ->
      let lookup () : int = force (thunk_at (id 0)) in
      let a = thunk (Symbol.text "reader-a") lookup () in
      let b = thunk (Symbol.text "reader-b") lookup () in
      let check x = assert (force a = x && force b = x && lookup () = x) in
      let before = lookup () and old = get sources.(0) in
      check before;
      let v = old lxor 2 in
      edit (0,v);
      check (before + quantize v - quantize old);
      edit (0,old); check before;
      edit (0,v); edit (0,old); check before;
      for j=first to 2*n-1 do
        assert (not (dirty j));
        assert (value.(j) = (if j<n then join j else leaf (j-n)))
      done));
  let ask out = Array.iteri (fun r root -> out.(r) <- force root) roots in
  edit,ask

"""
paths = """(* Mark the union of changed paths and visit it from the boundary. *)
  let rec invalidate j =
    if not (dirty j) then (
      mark j;
      if j >= 2*first then invalidate (j/2))
  in
  let rec settle j =
    if dirty j then (
      clean j;
      if j < n then (
        settle (2*j); settle (2*j+1);
        value.(j) <- join j))
  in
  let flush () =
    for p=0 to !len-1 do
      let j = !work.(p) in
      clean j;
      let v = leaf (j-n) in
      if v <> value.(j) then (
        value.(j) <- v;
        if j < 2*first then publish j else invalidate (j/2))
    done;
    for j=first to 2*first-1 do
      if dirty j then (
        let old = value.(j) in
        settle j;
        if value.(j) <> old then publish j)
    done
  in"""
upward = """(* All leaves have equal depth. FIFO settles both children before
     their parent. Stop at any unchanged partial sum. *)
  let flush () =
    let p = ref 0 in
    while !p < !len do
      let j = !work.(!p) in
      incr p; clean j;
      let v = if j >= n then leaf (j-n) else join j in
      if v <> value.(j) then (
        value.(j) <- v;
        if j < 2*first then publish j else enqueue (j/2))
    done
  in"""

# Compute an independent delta sum from the final writes, verifying against
# full scans at opening and every 512 batches. Neither runs inside timing.
oracle = """if i>0 then Array.iter (fun (j,v) ->
        let r = j / width in
        totals.(r) <- totals.(r) + (1+(j mod width) mod 17)*(v/2-gold.(j)/2);
        gold.(j) <- v) edits.(i-1);
      Array.iteri (fun r answer ->
        if i mod 512 = 0 then (
          let expected = ref 0 in
          for j=0 to width-1 do
            expected:= !expected + (1+j mod 17)*(gold.(r*width+j)/2)
          done;
          if i=0 then totals.(r) <- !expected;
          assert (totals.(r) = !expected));
        assert (totals.(r) = answer); record answer) answers;"""


def generate(method, writes):
    s = previous.generate('treepeer' if method == 'treepeer' else 'both', writes)
    if method in ('compact', 'upward'):
        plan = sub(compact, '(* PROPAGATION *)', paths if method == 'compact' else upward)
        s = s[:s.index('let adapton () =')] + plan + s[s.index('let () =\n  let enabled'):]
    elif method == 'both':
        # Avoid retaining an extra snapshot of millions of edges in check mode.
        s = sub(s, 'if testing && (incr calls;', 'if testing && width <= 4096 && (incr calls;')
    s = sub(s, 'let gold = Array.copy initial', 'let totals = Array.make rows 0 in\n  let gold = Array.copy initial')
    return s[:s.index('if i>0 then Array.iter (fun (j,v)')] + oracle + s[s.index('\n      if args.(5)<>"peer"'):]


def build(writes):
    from browser import browser, native, root, directory
    repair.extend(driver.plans)
    driver.variant = lambda m: generate(m, writes)
    work = root / directory
    work.mkdir(exist_ok=True)
    paths_out, rules = {}, []
    for env, prefix, mode, lib in [('chrome', browser, 'js', 'js_of_ocaml'),
                                   ('native', native, 'exe', 'mtime.clock.os')]:
        for m in clients:
            for heap in (False, True):
                name = ('heap' if heap else '') + env + m
                src = driver.space_source(m, mode == 'js') if heap else driver.variant(m)
                if heap and writes == 3:
                    src = sub(src, 'Array.iter edit batch', 'Array.iter (burst edit) batch')
                (work / (name+'.ml')).write_text(prefix + src)
                paths_out[env, m, heap] = directory / (name + ('.bc.js' if mode == 'js' else '.exe'))
                rules.append(f'(executable (name {name}) (modules {name}) (modes {mode}) (libraries adapton incremental {lib}))')
    (work/'dune').write_text('\n'.join(rules))
    sp.run(['dune', 'build', '--profile', 'release', *paths_out.values()], cwd=root, check=True)
    return {key: root/'_build/default'/path for key, path in paths_out.items()}


def run(chrome, files, width, k, writes):
    from prefix_space import web

    def sample(env, m, mode):
        args = [mode, str(width), str(k), str(seed), 'peer' if m.endswith('peer') else 'adapton']
        path = files[env, m, mode == 'heap']
        if env == 'native':
            out = sp.check_output([path, *args], text=True).strip()
            return list(map(int, out.split())) if mode == 'heap' else out
        if mode == 'heap':
            return web(chrome, path.read_text(), args)
        page = chrome.new_page()
        page.set_default_timeout(180000)
        errors = []
        page.on('pageerror', lambda error: errors.append(str(error)))
        try:
            page.evaluate('s=>{globalThis.benchArgs=s}', ' '.join(['scope'] + args))
            page.add_script_tag(content=path.read_text())
            assert not errors, errors
            return page.evaluate('globalThis.benchResult')
        finally:
            page.close()

    times, heaps, phases = {}, {}, {}
    with open(f'scale-{width}.log', 'w') as log:
        for seed in seeds:
            print('Checking', width, seed)
            reference = None
            for m in clients:
                counts = None
                for env in ('native', 'chrome'):
                    trace, c = sample(env, m, 'check').split('#')
                    if reference is None:
                        reference = trace
                    assert trace == reference and (counts is None or counts == c), (m,env,seed)
                    counts = c
                    h = sample(env, m, 'heap')
                    heaps[env,m,seed] = h
                    print('HEAP', json.dumps([width,k,writes,seed,env,m,h]), file=log)
            for rep in range(5 if pairs else len(clients)):
                offset = (2*rep + seeds.index(seed)) % len(clients) if pairs else rep
                for env in (['native','chrome'] if (rep+seed)%2 else ['chrome','native']):
                    for m in clients[offset:] + clients[:offset]:
                        t = list(map(int, sample(env, m, 'time').split()))
                        if len(t) == batches+4:
                            a,b,c = t[-3:]
                            t = t[:-3]
                            assert 0 <= a <= b <= c <= t[0]
                            phases.setdefault((env,m,seed), []).append([a,b-a,c-b,t[0]-c])
                        assert len(t)==batches+1 and t==sorted(t) and t[0]>0
                        times.setdefault((env,m,seed), []).append(t)
                        print('TRACE', json.dumps([width,k,writes,seed,rep,env,m,t]), file=log)
                log.flush()
    for env in ('chrome','native'):
        curves = {}
        for m in clients:
            runs = [times[env,m,s] for s in seeds]
            if (env,m,seeds[0]) in phases:
                spans = [phases[env,m,s] for s in seeds]
                print('PHASE', json.dumps([16*width,k,writes,env,m,
                      [median(median(p[i] for p in r) for r in spans)/1000 for i in range(4)]]))
                with open(f'scale-{width}.log', 'a') as raw:
                    print('PHASE', json.dumps([env,m,spans]), file=raw)
            curve = [median(median(t[i] for t in r) for r in runs) for i in range(batches+1)]
            curves[m] = curve
            repairs = [median(t[-1]-t[0] for t in r)/1000 for r in runs]
            memory = [median(v)/1e6 for v in zip(*(heaps[env,m,s] for s in seeds))]
            print('SCALE', json.dumps([16*width,k,writes,env,m,
                  [curve[i]/1000 for i in (0,128,512,1024,2048,batches)], repairs, memory]))
        for m, peer in pairs.items():
            losses = [i for i,(x,y) in enumerate(zip(curves[m],curves[peer])) if x>=y]
            print('MATCH', width, env, m, max(losses,default=-1)+1 if batches not in losses else 'none')
        for m in clients[:-1]:
            losses = [i for i,(x,y) in enumerate(zip(curves[m],curves['treepeer'])) if x>=y]
            print('LEAD', width, env, m, max(losses,default=-1)+1 if batches not in losses else 'none')


if __name__ == '__main__':
    from playwright.sync_api import sync_playwright
    if sys.argv[1:2] in (['--opening'], ['--inputs'], ['--partial']):
        if sys.argv[1] == "--partial":
            import reduction_partial as reduction_opening
            pairs = reduction_opening.pairs
        elif sys.argv[1] == "--inputs":
            import reduction_inputs as reduction_opening
        else:
            import reduction_opening
        clients = reduction_opening.clients
        baseline = generate
        generate = lambda m, w: reduction_opening.generate(m, w, baseline)
        del sys.argv[1]
    writes, k = map(int, sys.argv[1:3])
    assert writes in (1,3) and k in (1,8)
    files = build(writes)
    with sync_playwright() as pw:
        chrome = pw.chromium.launch(executable_path=shutil.which('google-chrome'),
                                    args=['--js-flags=--max-old-space-size=6144'])
        for width in map(int, sys.argv[3:]):
            assert width in (1024,4096,16384,65536)
            run(chrome, files, width, k, writes)
        chrome.close()
