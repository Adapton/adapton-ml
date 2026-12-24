"""Compare flat reductions with settled children and midpoint trees."""
from wide import variant as wide, sub, folder

clients = ['fixed','settled','indexed','tree','peer','treepeer']


def tree(peer):
    make = 'I.map2 l r ~f:(+)' if peer else 'make (2*n+mid) join (l,r)'
    observe = 'I.observe' if peer else ''
    return f"""  let rec build lo hi =
    if hi-lo=1 then leaves.(lo)
    else
      let mid = (lo+hi)/2 in
      let l = build lo mid in
      let r = build mid hi in
      {make} in
  let roots = Array.init rows (fun r -> {observe} (build (r*width) ((r+1)*width))) in
"""


def variant(method):
    assert method in clients
    s = wide('skip' if method=='indexed' else 'fixed')
    check = 'assert (c.reevaluations=rows*(k+(if i mod 8=0 then 1 else 0)))'
    if method in ('settled','indexed'):
        code = (folder/'settled.ml').read_text()
        if method=='indexed':
            code = sub(code, """        for i=0 to width-1 do
          let x = t.trace.(i) in
          if x.signaled then settle x
        done;""", """        let rec loop pos =
          let i = next_signal t pos in
          if i>=0 then (settle t.trace.(i); loop (i+1)) in
        loop 0;""")
        s = sub(s,'  let ask out = Array.iteri (fun r h -> out.(r)<-demand h) roots in',code)
        s = sub(s,check,'assert (c.reevaluations=rows*k)')
    elif method=='tree':
        s = s[:s.index('  let leaf s = quantize')] + """  let leaf (i,s) = weight (i mod width) * quantize (read s) in
  let leaves = Array.mapi (fun i s -> make (n+1+i) leaf (i,s)) sources in
""" + s[s.index('  let demand h : int ='):]
        s = s[:s.index('  let sum r =')] + """  let join (l,r) =
    let a = demand l in
    let b = demand r in
    a+b in
""" + tree(False) + s[s.index('  let edit (i,v) = write true'):]
        s = sub(s,'assert (c.edge_signals=2*rows*k);','assert (c.edge_signals>=2*rows*k);')
        s = sub(s,check,'assert (if i mod 8=0 then c.reevaluations>rows*k else c.reevaluations=rows*k)')
    elif method=='treepeer':
        s = s[:s.index('  let leaves = Array.map (fun x -> I.map')] + """  let leaves = Array.mapi (fun i x ->
    I.map (I.Var.watch x) ~f:(fun v -> weight (i mod width) * quantize v)) sources in
""" + tree(True) + s[s.index('  let edit (i,v) = I.Var.set'):]
    return s


def main(width, k, clients=clients, variant=variant, *, long_batches=None):
    import json
    import shutil
    import subprocess as sp
    from playwright.sync_api import sync_playwright
    from browser import browser, native, root, directory

    assert width in ((1024, 4096) if long_batches else (8, 32, 128, 512)) and k in (1, 8)
    samples = 1 + (long_batches or 128)
    work = root / directory
    work.mkdir(exist_ok=True)
    rules, paths = [], {}
    for env, prefix, mode, lib in [('chrome', browser, 'js', 'js_of_ocaml'),
                                   ('native', native, 'exe', 'mtime.clock.os')]:
        for method in clients:
            name = env + method
            paths[env, method] = directory / (name + ('.bc.js' if env == 'chrome' else '.exe'))
            (work / (name+'.ml')).write_text(prefix + variant(method))
            rules.append(f'(executable (name {name}) (modules {name}) (modes {mode}) (libraries adapton incremental {lib}))')
    (work/'dune').write_text('\n'.join(rules))
    sp.run(['dune', 'build', '--profile', 'release', *set(paths.values())], cwd=root, check=True)
    build = root / '_build/default'
    scripts = {m: (build / paths['chrome', m]).read_text() for m in clients}
    with sync_playwright() as pw:
        chrome = pw.chromium.launch(executable_path=shutil.which('google-chrome'))
        print('Chrome', chrome.version)

        def run(env, method, mode):
            system = 'peer' if method.endswith('peer') else 'adapton'
            args = [mode, str(width), str(k), str(seed), system]
            if env == 'native':
                return sp.check_output([build / paths[env, method], *args], text=True).strip()
            page = chrome.new_page()
            try:
                page.on('pageerror', lambda e: print('ERROR', e))
                page.evaluate('s=>{globalThis.benchArgs=s}', ' '.join(['scope']+args))
                page.add_script_tag(content=scripts[method])
                result = page.evaluate('globalThis.benchResult')
                assert result
                return result
            finally:
                page.close()

        for seed in (17, 42, 73):
            key = [width, k, seed]
            reference = None
            checks = {}
            for method in clients:
                for env in ('chrome', 'native'):
                    checked = run(env, method, 'check')
                    trace, counts = checked.split('#')
                    if reference is None:
                        reference = trace
                    assert trace == reference, (method,env,seed)
                    if not method.endswith('peer'):
                        assert checks.setdefault(method,counts)==counts
            if 'slotbits' in checks:
                # Private slots bypass named puts. All other engine work must match.
                def without_puts(counts):
                    return [row.split(',',1)[1] for row in counts.rstrip(';').split(';')]
                for m in ('slots','labelled','slotbits'):
                    assert without_puts(checks[m]) == without_puts(checks['direct'])
            elif not long_batches:
                assert checks['settled']==checks['indexed']
            if 'bits' in checks:
                assert checks['direct']==checks['bits']
            for method,counters in checks.items():
                rows = [list(map(int,x.split(','))) for x in counters.rstrip(';').split(';')]
                assert len(rows)==samples and all(len(row)==11 for row in rows)
                print('COUNTS', json.dumps(key+[method,rows], separators=(',', ':')))
            for rep in range(len(clients)):
                for env in (['chrome','native'] if (rep+seed)%2 else ['native','chrome']):
                    for method in clients[rep:]+clients[:rep]:
                        data = [list(map(int, x.split())) for x in run(env, method, 'time').split('|')]
                        v = data[0]
                        assert len(v) == samples and v == sorted(v) and v[0] > 0
                        print('TRACE', json.dumps(key+[rep,env,method]+data, separators=(',', ':')))
        chrome.close()


if __name__ == '__main__':
    import sys
    main(int(sys.argv[1]), int(sys.argv[2]))
