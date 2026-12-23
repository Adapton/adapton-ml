"""Run the scope equality comparisons without modifying the engine."""
from pathlib import Path

folder = Path(__file__).resolve().parent
clients = ['stock', 'source', 'env', 'both', 'peer', 'typedpeer']


def sub(s, old, new):
    assert s.count(old) == 1, old
    return s.replace(old, new)


def variant(method):
    s = (folder / 'scope_dynamic.ml').read_text()
    s = sub(s, 'let projected input =',
            (folder / 'scope_equality.ml').read_text() + '\nlet projected input =')
    if method in ('source', 'both'):
        s = sub(s, 'let input,update,validate = editor strategy in\n  let send',
                'let input,update,validate = changed_editor strategy in\n  let send')
        s = sub(s, 'cell (id j 0) (input j)', 'cell (id j 0) (0,input j)')
        s = sub(s, '(get src.(j))', '(snd (get src.(j)))')
        s = sub(s, 'let edit j x = poke src.(j) x', '''let version = ref 0 in
  let edit j x = incr version; poke src.(j) (!version,x)''')
    if method in ('env', 'both'):
        # Canonicalize equal outputs and compare changed versions in O(1).
        s = sub(s, 'put env.(0) initial;', '''put env.(0) (0,initial);
  let previous = Array.make m None in
  let publish_env j value =
    let next = match previous.(j) with
      | Some ((_,old) as entry) when equal_env old value -> entry
      | Some (version,_) -> version+1,value
      | None -> 0,value in
    previous.(j)<-Some next;
    put env.(j+1) next in''')
        s = sub(s, '(get env.(j))', '(snd (get env.(j)))')
        s = sub(s, 'put env.(j+1) value;', 'publish_env j value;')
    if method == 'typedpeer':
        s = sub(s, 'I.Cutoff.of_compare Stdlib.compare', 'I.Cutoff.of_equal equal_env')
    return s


def main(width, kind, policy, clients=clients, variant=variant, compare_counts=False):
    import json
    import shutil
    import subprocess as sp
    from playwright.sync_api import sync_playwright
    from browser import browser, native, root, directory

    assert width in (64, 512) and kind in ('near', 'far', 'uses')
    assert policy in ('lazy', 'plain')
    work = root / directory
    work.mkdir(exist_ok=True)
    rules, paths = [], {}
    for env, prefix, mode, lib in [('chrome', browser, 'js', 'js_of_ocaml'),
                                   ('native', native, 'exe', 'mtime.clock.os')]:
        for method in clients:
            name = env + ('stock' if method == 'peer' and not compare_counts else method)
            paths[env, method] = directory / (name + ('.bc.js' if env == 'chrome' else '.exe'))
            if method == 'peer' and not compare_counts:
                continue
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
            args = [mode, '50000', '9', str(seed), system+'-'+policy, str(width), kind]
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
            key = [width, kind, policy, seed]
            reference = counters = None
            for method in clients:
                for env in ('chrome', 'native'):
                    checked = run(env, method, 'check')
                    if compare_counts and not method.endswith('peer'):
                        checked, counts = checked.split('#')
                        if counters is None:
                            counters = counts
                        assert counters == counts, (seed, method, env, 'engine counts')
                    if reference is None:
                        reference = checked
                    assert checked == reference, (seed, method, env)
            work = [list(map(int, x.split(','))) for x in reference.split('|')[1].rstrip(';').split(';')]
            assert len(work) == 129 and work[0][1] == 50000
            if compare_counts:
                rows = [list(map(int,x.split(','))) for x in counters.rstrip(';').split(';')]
                assert len(rows) == 129 and all(len(row)==11 for row in rows)
                print('COUNTS', json.dumps(key+[rows], separators=(',', ':')))
            print('WORK', json.dumps(key+[work], separators=(',', ':')))
            for rep in range(len(clients)):
                for env in (['chrome','native'] if (rep+seed)%2 else ['native','chrome']):
                    for method in clients[rep:]+clients[:rep]:
                        data = [list(map(int, x.split())) for x in run(env, method, 'time').split('|')]
                        v = data[0]
                        assert len(v) == 129 and v == sorted(v) and v[0] > 0
                        print('TRACE', json.dumps(key+[rep,env,method]+data, separators=(',', ':')))
        chrome.close()


if __name__ == '__main__':
    import sys
    main(int(sys.argv[1]), sys.argv[2], sys.argv[3])
