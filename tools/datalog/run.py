"""Paired timing, exhaustive answer checks, operation counts and retained heap."""
import json
from pathlib import Path
from statistics import median
import shutil
import subprocess as sp
import sys

from playwright.sync_api import sync_playwright
here = Path(__file__).resolve().parent
sys.path.insert(0, str(here.parent/'report030'))
from browser import browser, native, root
from prefix_space import web

space = """
let live () = Gc.full_major (); (Gc.stat ()).live_words * (Sys.word_size / 8)
let heap_session held construct =
  let base = live () in
  let repair = construct () in
  let first = live () in
  repair ();
  let last = live () in
  ignore (Sys.opaque_identity (held,repair));
  Printf.printf "[%d,%d,%d]" base first last
"""
chrome_space = """
let heap_session held construct =
  let register name f =
    J.Unsafe.set J.Unsafe.global name (J.wrap_callback (fun _ -> f ())) in
  J.Unsafe.set J.Unsafe.global "held" held;
  register "openGraph" (fun () -> register "repairGraph" (construct ()))
"""


def build():
    directory = Path('tools/datalog/build_reach')
    work = root / directory
    work.mkdir(exist_ok=True)
    rules, paths = [], []
    for name, mode, lib, prefix, suffix in [
        ('reachnative', 'exe', 'mtime.clock.os', native+space, '.exe'),
        ('reachweb', 'js', 'js_of_ocaml', browser+chrome_space, '.bc.js')]:
        (work/(name+'.ml')).write_text(prefix+(here/'reach.ml').read_text())
        rules.append(f'(executable (name {name}) (modules {name}) (modes {mode}) (libraries adapton incremental {lib}))')
        paths.append(directory/(name+suffix))
    (work/'dune').write_text('\n'.join(rules))
    sp.run(['dune','build','--profile','release',*paths], cwd=root, check=True)
    return [root/'_build/default'/path for path in paths]


def run(chrome, case, groups, levels, seeds, steps):
    exe, path = build()
    js = path.read_text()
    clients = ['fresh','adapton','select']
    if case in ('switch','hidden'):
        clients.append('keep')

    def sample(env, method, mode, size, k, seed, length):
        args = list(map(str,[mode,method,case,size,k,seed,length]))
        if env=='native':
            return json.loads(sp.check_output([exe,*args], text=True))
        if mode=='heap':
            return web(chrome,js,args)
        page=chrome.new_page()
        try:
            errors=[]
            page.on('pageerror',lambda err:errors.append(str(err)))
            page.evaluate('s=>{globalThis.benchArgs=s}', ' '.join(['reach']+args))
            page.add_script_tag(content=js)
            assert not errors, errors
            result=page.evaluate('globalThis.benchResult')
            assert result and not result.startswith('ERROR'), (args,result)
            return json.loads(result)
        finally:
            page.close()

    history=sample('native','adapton','history',8,1,42,12)
    Path(f'reach-{case}-history.json').write_text(json.dumps(history))
    print('HISTORY',case, list(history))
    try:
        replay=sample('chrome','adapton','history',8,1,42,12)
        print('HISTORY-COMPARE',case,history==replay)
    except (AssertionError,ValueError) as err:
        print('HISTORY-DIAGNOSTIC',case,str(err)[:300])
    for k in levels:
        times, heaps, counts = {}, {}, {}
        with open(f'reach-{case}-{groups}-{k}.jsonl','w') as file:
            def record(*row):
                print(json.dumps(row),file=file,flush=True)
            for seed in seeds:
                def get(env,m,mode):
                    return sample(env,m,mode,groups,k,seed,steps)
                hashes=set()
                for m in clients:
                    for env in ('native','chrome'):
                        hashes.add(get(env,m,'check'))
                        lengths, work=get(env,m,'count')
                        assert sum(lengths)==192*groups and len(work)==steps+1
                        if env=='native':
                            counts[m,seed]=work
                        else:
                            assert counts[m,seed]==work
                        h=get(env,m,'heap')
                        heaps[env,m,seed]=h
                        record('check',seed,m,env,lengths,work,h)
                assert len(hashes)==1,hashes
                record('input',seed,hashes.pop())
                print('CHECK',case,groups,k,seed,'chunks',len(lengths),min(lengths),median(lengths),max(lengths))
                for rep in range(len(clients)):
                    for env in (['native','chrome'] if rep%2 else ['chrome','native']):
                        for m in clients[rep:]+clients[:rep]:
                            a=get(env,m,'time')
                            assert len(a)==steps+1 and a==sorted(a)
                            times.setdefault((env,m,seed),[]).append(a)
                            record('time',seed,m,env,rep,a)
        for env in ('native','chrome'):
            def curve(m,ss):
                return [median(median(t[i] for t in times[env,m,s]) for s in ss) for i in range(steps+1)]
            def lead(a,b):
                last=max((i for i,(x,y) in enumerate(zip(a,b)) if x>=y),default=-1)
                return last+1 if last<steps else None
            fresh=curve('fresh',seeds)
            for m in clients:
                c=curve(m,seeds)
                repairs=median(median(t[-1]-t[0] for t in times[env,m,s]) for s in seeds)
                mem=[median(col) for col in zip(*(heaps[env,m,s] for s in seeds))]
                cross=[lead(curve(m,[s]),curve('fresh',[s])) for s in seeds]
                print('RESULT',json.dumps([case,192*groups,k,env,m,
                      [c[i] for i in (0,1,4,12,48,steps)],repairs,mem,lead(c,fresh),cross]))
        for m in clients:
            samples=[v for seed in seeds for v in counts[m,seed][1:]]
            print('WORK',json.dumps([case,192*groups,k,m,
                [[median(a),sorted(a)[int(.95*len(a))],max(a)] for a in zip(*samples)]]))


if __name__=='__main__':
    with sync_playwright() as pw:
        chrome=pw.chromium.launch(executable_path=shutil.which('google-chrome'),
                                  args=['--js-flags=--max-old-space-size=6144'])
        run(chrome,sys.argv[1],int(sys.argv[2]),list(map(int,sys.argv[3:])),[17,42,73],120)
        chrome.close()
