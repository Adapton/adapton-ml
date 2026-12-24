"""Wide fixed traces with direct edge references and sparse signals."""
from scope_signaled import variant as narrow, helpers, skip
from scope_equality import folder, sub

# Up to 30 groups of 30 bits on both runtimes. Short traces use the
# summary directly. Allocate group words only for long traces.
wide_helpers = """
let set_bit (x:edge) b =
  match x.source.node with
  | N_thunk t ->
      let group = x.position / 30 and bit = 1 lsl (x.position mod 30) in
      if Array.length t.groups=0 then
        t.signaled_bits <- (if b then t.signaled_bits lor bit else t.signaled_bits land (lnot bit))
      else (
        let old = t.groups.(group) in
        let word = if b then old lor bit else old land (lnot bit) in
        t.groups.(group)<-word;
        let flag = 1 lsl group in
        t.signaled_bits <- (if word=0 then t.signaled_bits land (lnot flag)
                            else t.signaled_bits lor flag))
  | _ -> fail "expected a fixed owner"

let check_bits t =
  let words = Array.make (max 1 (Array.length t.groups)) 0 in
  Array.iteri (fun i (x:edge) ->
    assert (x.position=i);
    if x.live && x.signaled then
      words.(i/30)<-words.(i/30) lor (1 lsl (i mod 30))) t.trace;
  if Array.length t.groups=0 then assert (words.(0)=t.signaled_bits)
  else (
    assert (words=t.groups);
    let bits = ref 0 in
    Array.iteri (fun i w -> if w<>0 then bits:= !bits lor (1 lsl i)) words;
    assert (!bits=t.signaled_bits))

let has_signals t =
  if !counting then check_bits t;
  t.signaled_bits<>0

let first_bit bits =
  match bits land (-bits) with
""" + ''.join(f'  | {1<<i} -> {i}\n' for i in range(30)) + """
  | _ -> fail "expected nonempty word"

let next_signal t i =
  let bits = t.signaled_bits in
  if bits=0 then -1
  else if Array.length t.groups=0 then (
    let suffix = bits land (-1 lsl i) in
    first_bit (if suffix=0 then bits else suffix))
  else (
    let g = i/30 in
    let suffix = if g>=Array.length t.groups then 0
                 else t.groups.(g) land (-1 lsl (i mod 30)) in
    if suffix<>0 then g*30+first_bit suffix
    else
      let later = bits land (-1 lsl (g+1)) in
      let j = first_bit (if later=0 then bits else later) in
      j*30+first_bit t.groups.(j))
"""

# Also test a nested repair across group boundaries. The child signals
# the first read after the parent has already scanned past it.
def variant(method):
    s = narrow('fixed' if method == 'peer' else method)
    s = s[:s.index('let n,k,seed,width =')] + (folder/'wide.ml').read_text()
    s = sub(s, '      force child; answer)', '''      for _i=1 to 63 do ignore (get before) done;
      force child; answer)''')
    if method in ('fixed','peer'):
        return s
    s = sub(s,helpers,wide_helpers)
    s = s.replace('bit : int;', 'position : int;').replace('bit = 0;', 'position = 0;')
    s = sub(s, 'bit = (match en.stack', 'position = (match en.stack')
    s = sub(s, 'if i>=5 then fail "fixed scope capacity"; 1 lsl i',
            'if i>=900 then fail "wide trace capacity"; i')
    s = sub(s,'mutable signaled_bits : int;', 'mutable signaled_bits : int; mutable groups : int array;')
    s = s.replace('signaled_bits=0; body;', 'signaled_bits=0; groups=[||]; body;')
    s = sub(s, '      t.signaled_bits <- 0;', '''      t.signaled_bits <- 0;
      Array.fill t.groups 0 (Array.length t.groups) 0;''')
    s = sub(s,'          t.trace <- trace','''          if Array.length trace>30 && Array.length t.groups=0 then
            t.groups <- Array.make ((Array.length trace+29)/30) 0;
          t.trace <- trace''')
    s = sub(s,'      if args.(5)<>"peer" then (','''      ST.iter (fun (s:slot) -> match s.node with
        | N_thunk t -> check_bits t | _ -> ()) !g.slots;
      if args.(5)<>"peer" then (''')
    if method=='skip':
        s = sub(s,skip,'''
  if !counting then check_bits owner;
  let i = next_signal owner i in
  if i<0 then true else
''')
    return s


clients = ["fixed", "maintain", "mask", "skip", "peer"]


def main(width, k):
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
            reference = counters = None
            for method in clients:
                for env in ('chrome', 'native'):
                    checked = run(env, method, 'check')
                    trace, counts = checked.split('#')
                    if reference is None:
                        reference = trace
                    assert trace == reference, (method,env,seed)
                    if method != 'peer':
                        if counters is None:
                            counters = counts
                        assert counts == counters, (method,env,seed)
            rows = [list(map(int,x.split(','))) for x in counters.rstrip(';').split(';')]
            assert len(rows) == 129 and all(len(row)==11 for row in rows)
            print('COUNTS', json.dumps(key+[rows], separators=(',', ':')))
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
    main(int(sys.argv[1]), int(sys.argv[2]))
