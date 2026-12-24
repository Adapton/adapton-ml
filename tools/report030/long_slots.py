"""Single-reader signaling and sustained leads through 8192 editor batches."""
from slots import variant as private, sub

clients = ['slots', 'sole', 'slotbits', 'solebits', 'peer']
horizon = 8192


def variant(method):
    assert method in clients
    s = private({'sole': 'slots', 'solebits': 'slotbits'}.get(method, method))
    if method in ('sole', 'solebits'):
        # Only for these private leaves after opening. The sole reader is
        # a top-level row with no readers. Earlier writes coalesce via
        # the leaf's empty result. Keep the normal edge and mask setter.
        s = sub(s, '        signal s None no_id', '''        let x = s.readers.(0) in
        if testing then (
          assert (s.nreaders=1 && x.live && x.target==s && not x.signaled);
          assert (x.source.nreaders=0));
        set_signaled x true''')
    s = sub(s, 'Array.init 128 (fun step', f'Array.init {horizon} (fun step')
    s = sub(s, 'Array.make 129 0.', f'Array.make {horizon+1} 0.')
    return sub(s, 'for i=0 to 128 do', f'for i=0 to {horizon} do')


def leads(samples):
    """Each run of strict ordering of the two median curves, including ties."""
    from statistics import median
    for env in ('chrome', 'native'):
        curves = {}
        for m in clients:
            by_seed = [[median(x) for x in zip(*samples[env,m,seed])]
                       for seed in (17, 42, 73)]
            curves[m] = [median(x) for x in zip(*by_seed)]
        for m in clients[:-1]:
            runs = []
            for i, (a,b) in enumerate(zip(curves[m],curves['peer'])):
                state = (a>b)-(a<b)
                if not runs or state != runs[-1][1]:
                    runs.append([i,state])
            yield env,m,runs


def main(width, k):
    import gzip
    from collections import defaultdict
    samples = defaultdict(list)
    import json
    import shutil
    import subprocess as sp
    from playwright.sync_api import sync_playwright
    from browser import browser, native, root, directory

    assert width in (8, 32, 128, 512) and k in (1, 8)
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
    with sync_playwright() as pw, gzip.open('full.jsonl.gz','wt') as archive:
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
            for method,counters in checks.items():
                rows = [list(map(int,x.split(','))) for x in counters.rstrip(';').split(';')]
                assert len(rows)==horizon+1 and all(len(row)==11 for row in rows)
                assert rows[0][0]==16 and rows[0][3]==16*(width+1)
                scans = 0 if method.startswith('sole') else 16*k
                assert all(row==[0,0,0,0,0,16*k,16*k,0,0,scans,0] for row in rows[1:])
                print('COUNTS', json.dumps(key+[method,rows[0],rows[1],horizon], separators=(',', ':')))
            for rep in range(len(clients)):
                for env in (['chrome','native'] if (rep+seed)%2 else ['native','chrome']):
                    for method in clients[rep:]+clients[:rep]:
                        data = [list(map(int, x.split())) for x in run(env, method, 'time').split('|')]
                        v = data[0]
                        assert len(v) == horizon+1 and v == sorted(v) and v[0] > 0
                        samples[env,method,seed].append(v)
                        label = key+[rep,env,method]
                        print(json.dumps(label+data, separators=(',', ':')), file=archive)
                        print('TRACE', json.dumps(label+[v[::128],data[1]], separators=(',', ':')))
        chrome.close()
    for env,m,runs in leads(samples):
        print('LEADS', json.dumps([width,k,env,m,runs], separators=(',', ':')))


if __name__ == '__main__':
    import sys
    main(int(sys.argv[1]), int(sys.argv[2]))
