"""Run each potentially failed stabilization in its own process or page."""
import itertools
import json
from pathlib import Path
from statistics import median
import shutil
import subprocess as sp
import sys
from playwright.sync_api import sync_playwright

here=Path(__file__).resolve().parent
sys.path.insert(0,str(here.parent/'report030'))
from browser import browser, native, root

work=here/'build_flip'
work.mkdir(exist_ok=True)
src=(here/'flip.ml').read_text()
(work/'testweb.ml').write_text(browser+src)
(work/'testnative.ml').write_text(native+src)
(work/'dune').write_text("""
(executable (name testweb) (modules testweb) (modes js) (libraries adapton incremental js_of_ocaml))
(executable (name testnative) (modules testnative) (modes exe) (libraries adapton incremental mtime.clock.os))
""")
rel=work.relative_to(root)
sp.run(['dune','build','--profile','release',rel/'testweb.bc.js',rel/'testnative.exe'],cwd=root,check=True)
folder=root/'_build/default'/rel
script=(folder/'testweb.bc.js').read_text()


def sample(env,mode,client,n,k,seed,steps,initial=0,rev=0,order=0,delay=0):
    args=list(map(str,[mode,client,n,k,seed,steps,initial,rev,order,delay,1024]))
    if env=='native':
        return sp.check_output([folder/'testnative.exe',*args],text=True).strip()
    page=chrome.new_page()
    try:
        errors=[]
        page.on('pageerror',lambda e:errors.append(str(e)))
        page.evaluate('s=>{globalThis.benchArgs=s}',' '.join(['flip']+args))
        page.add_script_tag(content=script)
        assert not errors,errors
        return page.evaluate('globalThis.benchResult')
    finally:
        page.close()


def probe(env):
    for client in ['adapton','dual','one','prebuilt','rebuild']:
        for start,rev,order,delay in itertools.product(range(2),range(2 if client in ('adapton','dual') else 1),
                range(2 if client in ('adapton','dual') else 1),range(3 if client=='dual' else 1)):
            result=sample(env,'count',client,2,5,17,12,start,rev,order,delay)
            print('PROBE',json.dumps([env,client,start,rev,order,delay,result]))
            if client!='dual':
                assert result.startswith('ok '),result
            if client=='adapton':
                h=sample(env,'history',client,2,5,17,12,start,rev,order)
                print('HISTORY',env,start,rev,order,h)
                assert h.startswith('ok ')
                fixture=json.loads(sample(env,'fixture',client,2,5,17,2,start,rev,order))
                path=Path(f'flip-{start}-{rev}-{order}.json')
                if env=='native':
                    path.write_text(json.dumps(fixture))
                else:
                    assert fixture==json.loads(path.read_text())


def bench(env,n,k):
    methods=['fresh','cached','adapton','one','prebuilt','rebuild']
    seeds=[17,42,73]
    times={}
    for seed in seeds:
        for c in methods:
            v=sample(env,'count',c,n,k,seed,120)
            print('COUNT',env,n,k,c,seed,v)
            assert v.startswith('ok '),v
        for i in range(len(methods)):
            for c in methods[i:]+methods[:i]:
                v=sample(env,'time',c,n,k,seed,120)
                ts=list(map(float,v.split(',')))
                assert len(ts)==121 and ts==sorted(ts)
                times.setdefault((c,seed),[]).append(ts)
                print('TRACE',json.dumps([env,n,k,seed,i,c,ts]),file=raw,flush=True)
    def curve(c,ss):
        return [median(median(x[t] for x in times[c,s]) for s in ss) for t in range(121)]
    def lead(c,ss):
        last=max((i for i,(x,y) in enumerate(zip(curve(c,ss),curve('fresh',ss))) if x>=y),default=-1)
        return None if last==120 else last+1
    for c in methods:
        a=curve(c,seeds)
        repair=median(median(x[-1]-x[0] for x in times[c,s]) for s in seeds)
        print('FLIP',json.dumps([env,n,k,c,[a[i] for i in [0,1,4,12,48,120]],repair,
               lead(c,seeds),[lead(c,[s]) for s in seeds]]))


with sync_playwright() as pw,open('flip.log','w') as raw:
    chrome=pw.chromium.launch(executable_path=shutil.which('google-chrome'))
    for env in ['native','chrome']:
        probe(env)
        for n,k in [(100032,3),(100032,5),(100032,7),(1000128,5)]:
            bench(env,n,k)
    chrome.close()
