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


def build(markers=False):
    directory = Path('tools/forest/build_trace' if markers else 'tools/forest/build_forest')
    work = root / directory
    work.mkdir(exist_ok=True)
    rules, paths = [], []
    for name, mode, lib, prefix, suffix in [
        ('reachnative', 'exe', 'mtime.clock.os', native+space, '.exe'),
        ('reachweb', 'js', 'js_of_ocaml', browser+chrome_space, '.bc.js')]:
        if markers and name=='reachweb':
            assert 'performance.now()/1000' in prefix
            prefix=prefix.replace('performance.now()/1000','globalThis.tickForest()/1000')
        (work/(name+'.ml')).write_text(prefix+(here/'forest.ml').read_text())
        rules.append(f'(executable (name {name}) (modules {name}) (modes {mode}) (libraries adapton incremental {lib}))')
        paths.append(directory/(name+suffix))
    (work/'dune').write_text('\n'.join(rules))
    sp.run(['dune','build','--profile','release',*paths], cwd=root, check=True)
    return [root/'_build/default'/path for path in paths]


def run(chrome,n):
    exe, path = build()
    js = path.read_text()
    methods = ['fresh','cached','adapton','global','partition','delta','layers','staged']
    pattern = sys.argv[2] if len(sys.argv)>2 else 'segments'
    if pattern not in ('segments','sites','linked','tree','root'):
        raise ValueError(pattern)
    unit = pattern!='segments'
    if unit:
        methods=['scan','plain','named','whole','local','patch','unroll','cut']
    if pattern=='linked':
        methods.append('fused')
    tree = pattern in ('tree','root')
    k=1
    if tree:
        methods=['scan','tree','split']
    if pattern=='root':
        methods=['scan','deferred','indexed','tree','split','patch']
    polish = len(sys.argv)>3 and sys.argv[3]=='polish'
    if polish:
        assert pattern=='root'
        methods=['scan','indexed','compact','overlay','split','patch']
    sites = len(sys.argv)>3 and sys.argv[3]=='sites'
    if sites:
        assert pattern=='root'
        methods=['scan','sites','inline','k1','regular','patch']
    dual='direct' if unit else 'dual'
    seeds = [17,42,73]

    def sample(env,m,mode,size,width,seed,steps=120):
        args = list(map(str,[mode,m,size,width,seed,steps,pattern,k]))
        if env=='native':
            raw=sp.check_output([exe,*args],text=True).strip()
        elif mode=='heap':
            return web(chrome,js,args)
        else:
            page=chrome.new_page()
            try:
                errors=[]
                page.on('pageerror',lambda err:errors.append(str(err)))
                page.evaluate('s=>{globalThis.benchArgs=s}', ' '.join(['forest']+args))
                page.add_script_tag(content=js)
                assert not errors,errors
                raw=page.evaluate('globalThis.benchResult')
            finally:
                page.close()
        if raw.startswith('ERROR'):
            if m==dual and 'cyclic' in raw:
                print('REJECT',env,size,width,seed,raw[:180])
                return raw.split()[1]
            raise RuntimeError((args,raw))
        return json.loads(raw)

    if n==10000 and not polish:
        h=sample('native','deferred' if pattern=='root' else 'tree' if tree else 'named' if unit else 'adapton','history',32,0 if unit else 1,17,8)
        assert h==sample('chrome','deferred' if pattern=='root' else 'tree' if tree else 'named' if unit else 'adapton','history',32,0 if unit else 1,17,8)
        Path('forest-history.json').write_text(json.dumps(h))
        print('HISTORY matched')
    history_errors=[]
    if sites:
        k=3
        for m in ['sites','inline','k1','regular','maximum']:
            for env in ['native','chrome']:
                sample(env,m,'probe',n,0,17,8)
            h=sample('native',m,'history',32,0,17,8)
            actual=sample('chrome',m,'history',32,0,17,8)
            if h!=actual:
                Path(f'forest-history-{m}-native.json').write_text(json.dumps(h))
                Path(f'forest-history-{m}-chrome.json').write_text(json.dumps(actual))
                history_errors.append(m)
                print('HISTORY mismatch',m)
                continue
            Path(f'forest-history-{m}.json').write_text(json.dumps(h))
            print('PROBE and HISTORY matched',m)
    if polish and n==100000:
        for m in ['indexed','compact','overlay']:
            h=sample('native',m,'history',32,0,17,8)
            assert h==sample('chrome',m,'history',32,0,17,8)
            Path(f'forest-history-{m}.json').write_text(json.dumps(h))
            print('HISTORY matched',m)
    for level in ([3] if pattern=="root" else [1,3,5] if tree else [0] if unit else [1,256] if n==10000 else [256,4096]):
        width,k=(0,level) if tree else (level,1)
        times,heaps,work={},{},{}
        with open(f'forest-{pattern}-{n}-{level}.jsonl','w') as f:
            def record(*row):
                print(json.dumps(row),file=f,flush=True)
            for seed in seeds:
                answers=None
                for m in ([] if tree else [dual])+methods:
                    for env in ['native','chrome']:
                        result=sample(env,m,'check',n,width,seed)
                        if m==dual:
                            print('DUAL',env,n,width,seed,result if isinstance(result,str) else 'ok')
                            continue
                        a,w,lens=result
                        if tree and m not in ('scan','patch','overlay','named'):
                            assert sum(lens)==n//4
                            record('sizes',seed,m,env,lens)
                            if seed==17 and m in ('tree','compact','sites','inline','k1','regular') and env=='native':
                                print('BLOCKS',n,m,len(lens),min(lens),median(lens),max(lens))
                        if answers is None:
                            answers=a
                        assert len(a)==121 and a==answers and a==a[::-1],(m,seed,env)
                        h=sample(env,m,'heap',n,width,seed)
                        heaps[env,m,seed]=[x-h[0] for x in h[1:]]
                        work[env,m,seed]=w
                        record('check',seed,m,env,a,w,h)
                print('CHECK',n,width,seed)
                for rep in range(6 if (polish or sites) and n==100000 else 3):
                    i=rep if (polish or sites) and n==100000 else 2*rep if pattern=='root' else rep if tree else 3*rep
                    for m in methods[i:]+methods[:i]:
                        for env in ['native','chrome']:
                            a=sample(env,m,'time',n,width,seed)
                            assert len(a)==121 and a==sorted(a)
                            times.setdefault((env,m,seed),[]).append(a)
                            record('time',seed,m,env,rep,a)
        for env in ['native','chrome']:
            def curve(m,ss):
                return [median(median(t[i] for t in times[env,m,s]) for s in ss) for i in range(121)]
            def lead(a,b):
                last=max((i for i,(x,y) in enumerate(zip(a,b)) if x>=y),default=-1)
                return last+1 if last<120 else None
            fresh=curve(methods[0],seeds)
            for m in methods:
                c=curve(m,seeds)
                repairs=median(median(t[-1]-t[0] for t in times[env,m,s]) for s in seeds)
                mem=[median(col) for col in zip(*(heaps[env,m,s] for s in seeds))]
                cross=[lead(curve(m,[s]),curve(methods[0],[s])) for s in seeds]
                counts=[median(col) for col in zip(*(work[env,m,s] for s in seeds))]
                print('TREE' if tree else 'FOREST',json.dumps([env,n,dict(k1=1,regular=0).get(m,level),m,[c[i] for i in (0,1,4,12,48,120)],repairs,mem,
                      lead(c,fresh),cross,counts]))


    assert not history_errors,history_errors

if __name__=='__main__':
    with sync_playwright() as pw:
        chrome=pw.chromium.launch(executable_path=shutil.which('google-chrome'))
        run(chrome,int(sys.argv[1]))
        chrome.close()
