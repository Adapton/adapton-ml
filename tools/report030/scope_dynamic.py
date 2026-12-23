"""Compare dynamic last-use maintenance, full reindexing and no trimming."""
import json
import shutil
import subprocess as sp
import sys
from playwright.sync_api import sync_playwright
from browser import browser, native, root, directory

def code(js):
    return (browser if js else native) + (root/directory.parent/'scope_dynamic.ml').read_text()

def main(width,kind):
    assert width in (64,512) and kind in ("near","far","uses")
    work = root/directory
    work.mkdir(exist_ok=True)
    rules = []
    for name,mode,lib in [('webprobe','js','js_of_ocaml'),('nativeprobe','exe','mtime.clock.os')]:
        (work/(name+'.ml')).write_text(code(mode=='js'))
        rules.append(f'(executable (name {name}) (modules {name}) (modes {mode}) (libraries adapton incremental {lib}))')
    (work/'dune').write_text('\n'.join(rules))
    sp.run(['dune','build','--profile','release',directory/'webprobe.bc.js',directory/'nativeprobe.exe'],cwd=root,check=True)
    build = root/'_build/default'/directory
    script = (build/'webprobe.bc.js').read_text()
    with sync_playwright() as pw:
        chrome = pw.chromium.launch(executable_path=shutil.which('google-chrome'))
        print('Chrome',chrome.version)
        def run(env,m,mode):
            args = [mode,'50000','9',str(seed),m,str(width),kind]
            if env=='native':
                return sp.check_output([build/'nativeprobe.exe',*args],text=True).strip()
            page = chrome.new_page()
            try:
                page.on('pageerror',lambda e: print('ERROR',e))
                page.evaluate('s=>{globalThis.benchArgs=s}',' '.join(['scope']+args))
                page.add_script_tag(content=script)
                value = page.evaluate('globalThis.benchResult')
                assert value
                return value
            finally:
                page.close()
        clients = [s+'-'+k for k in ('plain','index','rebuild') for s in ('adapton','peer')]
        for seed in (17,42,73):
            reference = None
            counts = {}
            for m in clients:
                checked = run('native',m,'check')
                assert checked == run('chrome',m,'check')
                trace, work = checked.split('|')
                if reference is None:
                    reference = trace
                assert trace==reference
                v = [list(map(int,item.split(','))) for item in work.rstrip(';').split(';')]
                assert len(v)==129 and v[0][1]==50000
                group = 'plain' if m.endswith('plain') else 'trim'
                assert counts.setdefault(group,v)==v
                print('WORK',json.dumps([width,kind,seed,m,v],separators=(',',':')))
            print('CHECK',width,kind,seed,reference.split('/')[1:9])
            for rep in range(len(clients)):
                for env in (['chrome','native'] if (rep+seed)%2 else ['native','chrome']):
                    for m in clients[rep:]+clients[:rep]:
                        v = list(map(int,run(env,m,'time').split()))
                        assert len(v)==129 and 0<v[0] and v==sorted(v)
                        print('TRACE',json.dumps([width,kind,seed,rep,env,m,v],separators=(',',':')))
        chrome.close()


if __name__=='__main__':
    main(int(sys.argv[1]),sys.argv[2])
