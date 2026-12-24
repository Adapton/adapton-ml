"""Generate diagnostic builds from the current scope benchmark and engine."""
from pathlib import Path

folder = Path(__file__).resolve().parent
engine = folder.parents[1] / 'src/engine.ml'


def sub(s, old, new):
    assert s.count(old) == 1, old
    return s.replace(old, new)


# One active bucket. Suspend the caller when entering a nested probe.
# Skip physical hits in the equality timer. Count them independently.
meter = """
module Meter = struct
  let elapsed = Array.make 9 0. and calls = Array.make 9 0
  let current = ref 0 and last = ref 0. and hits = ref 0
  let switch k =
    let t = now () and p = !current in
    elapsed.(p) <- elapsed.(p) +. (t -. !last);
    last:=t; current:=k; p
  let enter k =
    calls.(k)<-calls.(k)+1;
    switch k
  let leave p = ignore (switch p)
  let start () =
    Array.fill elapsed 0 9 0.; Array.fill calls 0 9 0;
    current:=0; hits:=0; last:=now ()
  let report () =
    leave 0;
    let ints a = String.concat " " (Array.to_list (Array.map string_of_int a)) in
    " | " ^ ints (Array.map (fun x -> int_of_float (1e6 *. x +. 0.5)) elapsed)
    ^ " | " ^ ints calls ^ " " ^ string_of_int !hits
end
"""


def profile(s):
    code = engine.read_text()
    code = sub(code, 'a == b || (try compare a b = 0 with Invalid_argument _ -> false)',
               '''if a == b then (incr Meter.hits; true) else (
    (* In this client the input is a triple and environments have >=64 slots. *)
    let p = Meter.enter (if Obj.is_block a && Obj.size a=3 then 2 else 3) in
    let r = try compare a b = 0 with Invalid_argument _ -> false in
    Meter.leave p; r)''')
    code = sub(code, 'let signal (target', 'let raw_signal (target')
    code = sub(code, '(* (history mode) Nominal', '''let signal target fresh from =
  let p = Meter.enter 4 in
  raw_signal target fresh from;
  Meter.leave p

(* (history mode) Nominal''')
    code = sub(code, 'let install ~poke id node =', 'let raw_install ~poke id node =')
    code = sub(code, 'let put_node ?', '''let install ~poke id node =
  let p = Meter.enter (if poke then 5 else 6) in
  let r = raw_install ~poke id node in
  Meter.leave p; r

let put_node ?''')
    code = sub(code, '  !e.meta <- !e.meta + 1;\n  let m = !e.meta in\n  (match !e.stack with',
               '''  let bucket = Meter.enter 7 in
  !e.meta <- !e.meta + 1;
  let m = !e.meta in
  (match !e.stack with''')
    code = sub(code, '  v\n\nlet force_slot', '  Meter.leave bucket; v\n\nlet force_slot')
    s = sub(s, 'open Adapton', 'open Adapton\n' + meter + '\nmodule Measured = struct\n' +
            code + '\nend\nopen Measured')
    s = sub(s, 'let check prev', 'let raw_check prev')
    s = sub(s, 'module Positions', '''let check prev input =
  let p = Meter.enter 8 in
  let r = raw_check prev input in
  Meter.leave p; r

module Positions''')
    s = sub(s, '    ask ();', '''    let p = Meter.enter 1 in
    ask (); Meter.leave p;
    if i=0 then Meter.start ();''')
    return sub(s, '  else publish (String.concat', '''  else
    let suffix = Meter.report () in
    let emit a = publish (a ^ suffix) in emit (String.concat''')


def variant(method):
    s = (folder / 'scope_dynamic.ml').read_text()
    if method == 'profile':
        return profile(s)
    if method in ('tag', 'both'):
        s = sub(s, 'cell (id j 0) (input j)', 'cell (id j 0) (0,input j)')
        s = sub(s, '(get src.(j))', '(snd (get src.(j)))')
        s = sub(s, 'let edit j x = poke src.(j) x', '''let serial = ref 0 in
  let edit j x =
    if testing then assert (snd (get src.(j)) <> x);
    incr serial; poke src.(j) (!serial,x)''')
    if method in ('side', 'both'):
        s = sub(s, 'let handles = Array.make m None', 'let answers = Array.make m [||]')
        s = sub(s, 'let done_field = [Proj.field 0] in\n  let demand t : unit = force_at t done_field',
                'let demand t : unit = force t')
        s = sub(s, '    (),result in', '    answers.(j)<-result in')
        s = sub(s, '    handles.(j) <- Some t;\n', '')
        s = sub(s, 'Array.map (fun t -> snd (Option.get (peek_thunk (Option.get t)))) handles',
                'Array.copy answers')
    return s


clients = ['stock', 'tag', 'side', 'both', 'peer', 'profile']


def main(width, kind, policy):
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
            name = env + ('stock' if method == 'peer' else method)
            paths[env, method] = directory / (name + ('.bc.js' if env == 'chrome' else '.exe'))
            if method == 'peer':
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
            system = 'peer' if method == 'peer' else 'adapton'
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
            reference = None
            for method in clients:
                for env in ('chrome', 'native'):
                    checked = run(env, method, 'check')
                    if reference is None:
                        reference = checked
                    assert checked == reference, (seed, method, env)
            work = [list(map(int, x.split(','))) for x in reference.split('|')[1].rstrip(';').split(';')]
            assert len(work) == 129 and work[0][1] == 50000
            print('WORK', json.dumps(key+[work], separators=(',', ':')))
            counts = None
            for rep in range(len(clients)):
                for env in (['chrome','native'] if (rep+seed)%2 else ['native','chrome']):
                    for method in clients[rep:]+clients[:rep]:
                        data = [list(map(int, x.split())) for x in run(env, method, 'time').split('|')]
                        v = data[0]
                        assert len(v) == 129 and v == sorted(v) and v[0] > 0
                        if method == 'profile':
                            assert list(map(len, data)) == [129, 9, 10]
                            if counts is None:
                                counts = data[2]
                            assert counts == data[2] and counts[7] == counts[8] == sum(x[0] for x in work[1:])
                        print('TRACE', json.dumps(key+[rep,env,method]+data, separators=(',', ':')))
        chrome.close()


if __name__ == '__main__':
    import sys
    main(int(sys.argv[1]), sys.argv[2], sys.argv[3])
