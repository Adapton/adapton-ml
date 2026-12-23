"""Replay the polished scope clients in Chrome and native OCaml, release profile."""
import json
import shutil
import subprocess as sp
from pathlib import Path
from playwright.sync_api import sync_playwright

root = Path(__file__).resolve().parents[2]
directory = Path('tools/report030/browser_build')
methods = ['general', 'bespoke', 'fresh', 'peer']
browser = """
module J = Js_of_ocaml.Js
let args = Array.of_list (String.split_on_char ' '
  (J.to_string (J.Unsafe.js_expr "globalThis.benchArgs")))
let now () : float = (J.Unsafe.fun_call
  (J.Unsafe.js_expr "(function(){return performance.now()/1000})") [||])
let publish s = J.Unsafe.set J.Unsafe.global "benchResult" (J.string s)
"""
native = """
let args = Sys.argv
let now () = Mtime.Span.to_float_ns (Mtime_clock.elapsed ()) *. 1e-9
let publish = print_endline
"""
# Verification runs compare the complete generated input, chunk cuts and
# removal schedule, in addition to the driver's oracle after each demand.
finish = """
let () =
  let ints a = String.concat "," (Array.to_list (Array.map string_of_int a)) in
  if mode="check" then publish (ints (Array.map encode program)^";"^ints starts^";"^ints edits)
  else publish (String.concat " " (Array.to_list (Array.map (Printf.sprintf "%.0f") !samples)))
"""


def build():
    work = root / directory
    work.mkdir(exist_ok=True)
    targets = []
    rules = []
    for width, source in [(1, 'single'), (8, 'scope')]:
        text = (work.parent / 'polished' / (source+'.ml')).read_text()
        text = text.replace('Sys.argv', 'args').replace('Sys.time()', 'now()')
        text = text[:text.rindex(' )times;')] + ' )times; samples := times\n'
        for backend, prefix, libs, ext, mode in [
            ('chrome', browser, 'js_of_ocaml', '.bc.js', 'js'),
            ('native', native, 'mtime.clock.os', '.exe', 'exe')]:
            name = backend + str(width)
            encode = 'x = x' if width == 1 else '(key,op) = key*3+op'
            code = prefix + """
let samples = ref [||]
let () = let on = ref false in assert (on := true; true);
  if not !on then failwith "oracle assertions disabled"
""" + text + 'let encode '+encode+'\n' + finish
            (work/(name+'.ml')).write_text(code)
            rules.append(f'(executable (name {name}) (modules {name}) (modes {mode}) (libraries adapton incremental {libs}))')
            targets.append(str(directory/(name+ext)))
    (work/'dune').write_text('\n'.join(rules))
    sp.run(['dune', 'build', '--profile', 'release', *targets], cwd=root, check=True)
    return root / '_build/default' / directory


def main():
    folder = build()
    with sync_playwright() as pw:
        chrome = pw.chromium.launch(executable_path=shutil.which('google-chrome'))
        print('Chrome', chrome.version)
        for width in (1, 8):
            script = (folder/f'chrome{width}.bc.js').read_text()
            def run(env, method, mode):
                args = [mode, '50000', '9', str(seed), method, str(width)]
                if env == 'native':
                    return sp.check_output([folder/f'native{width}.exe', *args], text=True).strip()
                page = chrome.new_page()
                try:
                    page.on('pageerror', lambda err: print('ERROR', err))
                    page.evaluate('s=>{globalThis.benchArgs=s}', ' '.join(['scope']+args))
                    page.add_script_tag(content=script)
                    result = page.evaluate('globalThis.benchResult')
                    assert result, (env, method, mode, width, seed)
                    return result
                finally:
                    page.close()
            for seed in (17, 42, 73):
                reference = run('native', 'fresh', 'check')
                for env in ('chrome', 'native'):
                    for method in methods:
                        assert run(env, method, 'check') == reference
                    print('CHECK', width, seed, env, reference.split(';')[-1][:30])
                for rep in range(4):
                    for env in (['chrome','native'] if rep%2==0 else ['native','chrome']):
                        for method in methods[rep:]+methods[:rep]:
                            values = list(map(int, run(env, method, 'time').split()))
                            assert len(values)==129 and 0 < values[0] and values==sorted(values)
                            print('WEB', json.dumps([width,seed,rep,env,method,values],separators=(',',':')))
        chrome.close()


if __name__ == '__main__':
    main()
