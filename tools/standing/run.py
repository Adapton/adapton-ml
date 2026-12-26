"""Reuse the polished drivers, including the complete-answer checks.
Generate the two matched controls from the same peer body to prevent drift."""
import json
from pathlib import Path
import shutil
import subprocess as sp
import sys

import os
here = Path(__file__).resolve().parent
SEEDS = [int(x) for x in os.environ.get('STANDING_SEEDS', '17 42 73').split()]
src = here.parent / 'report030'
sys.path.insert(0, str(src))
from browser import browser, native, root, finish
from playwright.sync_api import sync_playwright


def controls(body):
    # Only the first-chunk control uses structural equality at sorted nodes.
    body = body.replace('  I.State.set_max_height_allowed I.State.t 8192;', '')
    if 'let cutoff_run node=' in body:
        a = body.index('let cutoff_run node=')
        b = body.index('let source i', a)
        body = body[:a] + 'let cutoff_run node=if fraction=0 then I.structural node else node in ' + body[b:]
    for name, backend in [('fixed', 'Fixed'), ('standing', 'Scheduled')]:
        yield f'let {name} =\n let module I = Adapters.{backend} () in\n' + body


def original_scopes(code):
    """Keep step, check, direct, general and lookup from the polished sources."""
    old = ' let lp=Loop.make ~name:(Symbol.text "scope") items ~init f in'
    assert code.count(old) == 1
    code = code.replace(old, """
 let ask =
  if ordered then (
    let group = Standing.group () in
    ignore (Standing.loop group ~name:(Symbol.text "scope") items ~init f);
    fun () -> Standing.stabilize group)
  else (
    let lp=Loop.make ~name:(Symbol.text "scope") items ~init f in
    fun () -> ignore(force(Option.get lp.root))) in""")
    code = code.replace(' let ask ()=ignore(force(Option.get lp.root)) in','')
    code = code.replace('let incremental init f=', """let requested = args.(5)
let ordered = requested="sd-general" || requested="sd-bespoke"
let ordinary = match requested with
 | "sd-general" -> "general" | "sd-bespoke" -> "bespoke" | other -> other
let calls = ref []
let incremental init f=""")
    # Instrument check runs only. Compare the ordered step sequence, including
    # demand boundaries, with the ordinary client of the same algorithm.
    code = code.replace('let step read publish', 'let visited = ref []\nlet step read publish')
    code = code.replace('let env=get before in','if mode="check" then visited:=a:: !visited;\n let env=get before in')
    code = code.replace('  ask();times.', '  ask();if mode="check" then (calls:=(-1):: !visited @ !calls; visited:=[]);times.')
    code = code.replace('Sys.getenv_opt "SCOPE_EDITS" = Some "reach"', 'args.(7)="reach"')
    code = code.replace('match client with', 'match ordinary with')
    code = code.replace('seed,client,width=', 'seed,_client,width=')
    code = code.replace('Stdlib.List.mem args.(5)', 'Stdlib.List.mem ordinary')
    code = code.replace('if args.(5)="general"', 'if ordinary="general"')
    assert 'Standing.loop group' in code and 'calls:=' in code
    return code


def driver(case):
    if case == 'sort':
        d = src / 'demand'
        code = (d/'demand.ml').read_text()
        a = code.index('let run peer =')
        b = code.index('let ()=match Sys.argv.(3)')
        body = code[a+len('let run peer ='):b]
        # Put the instantiation inside the function (after the timer starts).
        extra = '\n'.join(controls(body))
        extra = extra.replace('let fixed =','let fixed peer =').replace('let standing =','let standing peer =')
        pre = 'module Sorts = struct\n' + (d/'sorts.ml').read_text() + '\nend\n'
        code = code[:b] + extra + code[b:].replace('|"fresh"', '|"fixed"->fixed true|"standing"->standing true|"fresh"')
        return pre + code
    code = (src/'polished'/f'{case}.ml').read_text()
    rev = case == 'reversal'
    start = 'let peer chunks =' if rev else 'let peer () ='
    a = code.index(start)
    b = code.index('let trial' if rev else 'let ()=', a)
    body = code[a+len(start):b]
    extra = '\n'.join(controls(body))
    extra = extra.replace('let fixed =', 'let fixed '+('chunks' if rev else '()')+' =')
    extra = extra.replace('let standing =', 'let standing '+('chunks' if rev else '()')+' =')
    code = code[:b] + extra + code[b:]
    code = code.replace('Sys.argv','args').replace('Sys.time()', 'now()')
    if rev:
        code = code.replace('then peer else if inc', 'then peer else if args.(5)="fixed" then fixed else if args.(5)="standing" then standing else if inc')
        code = code[:code.index(' if mode="time" then (')] + """
 ignore rep;
 publish (String.concat " " (Array.to_list (Array.map (Printf.sprintf "%.0f") times)))
""" + code[code.rindex('let () ='):]
        return code
    code = code.replace(';"peer"]',';"peer";"fixed";"standing"]')
    code = code.replace('then peer() else', 'then peer() else if args.(5)="fixed" then fixed() else if args.(5)="standing" then standing() else')
    code = code.replace('| "peer"->peer()', '| "peer"->peer() | "fixed"->fixed() | "standing"->standing()')
    assert code.count('fixed()') == 1
    code = original_scopes(code)
    export = finish.replace('^ints edits)', '^ints edits^"#"^ints (Array.of_list !calls))')
    encode = 'x = x' if case=='single' else '(key,op) = key*3+op'
    return ('let samples = ref [||]\n' + code[:code.rindex(' )times;')]
            + ' )times; samples := times\nlet encode ' + encode + '\n' + export)


def build(scopes_only=False, generate=driver):
    work = here/'generated'
    work.mkdir(exist_ok=True)
    cases = ['single','scope'] if scopes_only else ['single','scope','reversal','sort']
    rules, targets = [], []
    adapters = 'module Adapters = struct\n'+(here/'adapters.ml').read_text()+'\nend\n'
    check = 'let () = let b=ref false in assert (b:=true;true); if not !b then failwith "assertions off"\n'
    for case in cases:
        for env, prefix, lib, ext, mode in [
                ('native',native,'mtime.clock.os','.exe','exe'),
                ('chrome',browser,'js_of_ocaml','.bc.js','js')]:
            if case=='sort' and env=='chrome':
                continue # the original packed sort keys exceed the JS integer range
            name = env+case
            code = (prefix if case!='sort' else '') + check + adapters + generate(case)
            (work/(name+'.ml')).write_text(code)
            rules.append(f'(executable (name {name}) (modules {name}) (modes {mode}) (libraries adapton incremental {lib}))')
            targets.append(str(work.relative_to(root)/(name+ext)))
    (work/'dune').write_text('\n'.join(rules))
    sp.run(['dune','build','--profile','release',*targets],cwd=root,check=True)
    return root/'_build/default'/work.relative_to(root)


def run(chrome, folder, case):
    sort = case in ('sort','first')
    exe = 'sort' if sort else case
    scope = case in ('scope','single','scope100','reach')
    if case in ('scope100','reach'):
        exe='scope'
    n = 100000 if sort or case in ('scope100','reach') else 50000
    clients = ['fresh','fixed','standing'] + (['general','bespoke'] if scope else ['adapton']) + (['incremental','structural'] if sort else ['peer'])
    if scope:
        clients=['general','sd-general','bespoke','sd-bespoke','peer','standing','fresh']
    reference={}
    for env in (['native'] if sort else ['native','chrome']):
        if env=='chrome':
            script=(folder/(env+exe+'.bc.js')).read_text()
        for seed in (SEEDS if scope else [12345,12346,12347]):
            def sample(client,mode):
                if sort:
                    args = [str(seed),'first' if case=='first' else '100',client,mode]
                elif scope:
                    args = [mode,str(n),'9',str(seed),client,'8' if exe=='scope' else '1',case]
                else:
                    args = [mode,str(n),str(seed),'0',client]
                if env=='native':
                    return sp.check_output([folder/(env+exe+'.exe'),*args],text=True).strip()
                page=chrome.new_page()
                try:
                    errors=[]
                    page.on('pageerror',lambda err:errors.append(str(err)))
                    page.evaluate('s=>{globalThis.benchArgs=s}', ' '.join([case]+args))
                    page.add_script_tag(content=script)
                    result=page.evaluate('globalThis.benchResult')
                    assert result and not errors, (args,errors)
                    return result
                finally:
                    page.close()
            checks=[sample(c,'check') for c in clients]
            if scope:
                schedule, calls = zip(*(v.split('#') for v in checks))
                assert len(set(schedule))==1 and reference.setdefault(seed,schedule[0])==schedule[0]
                if case=='reach':
                    # Reconstruct cross-chunk fanout independently from the
                    # emitted program and cuts, including the tie rule.
                    program, starts, edits = [list(map(int, seq.split(','))) for seq in schedule[0].split(';')]
                    last = [None]*8
                    counts = {}
                    start_set = set(starts)
                    for j, code in enumerate(program):
                        if j in start_set:
                            begin = j
                        key, op = divmod(code, 3)
                        if op:
                            last[key] = j
                            if j>=8:
                                counts[j] = 0
                        elif 8<=last[key]<begin:
                            counts[last[key]] += 1
                    assert edits == sorted(counts, key=lambda j:(-counts[j],j))[:64]
                traces=dict(zip(clients,calls))
                for algo in ('general','bespoke'):
                    trace=traces[algo]
                    assert trace==traces['sd-'+algo] and trace.count('-1')==129
                    assert reference.setdefault((seed,algo),trace)==trace
                    counts=[len([x for x in group.split(',') if x]) for group in trace.split('-1')[1:]]
                    print('STEPS',case,env,seed,algo,counts[-1],sum(counts[:-1]),max(counts[:-1]))
            print('CHECK',case,env,seed)
            for i in range(len(clients)):
                for c in clients[i:]+clients[:i]:
                    values=[int(x)/(1000 if sort else 1) for x in sample(c,'time').split()]
                    assert len(values)==129 and values==sorted(values) and values[0]>0
                    print('TIMES',json.dumps([case,n,env,seed,i,c,values]))


if __name__=='__main__':
    scopes_only='--scope' in sys.argv
    folder=build(scopes_only)
    with sync_playwright() as pw:
        chrome=pw.chromium.launch(executable_path=shutil.which('google-chrome'))
        for case in ['single','scope','scope100','reach'] + ([] if scopes_only else ['reversal','first','sort']):
            run(chrome,folder,case)
        chrome.close()
