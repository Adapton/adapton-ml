"""Report 030 scope trials. Reuse both polished checkers and their oracles."""
import json
import shutil
import subprocess as sp
import sys
from playwright.sync_api import sync_playwright
from browser import browser, native, directory, root, finish
from prefix_space import web, web_driver, native_driver

methods = ['general','bespoke','fixed-general','fixed-bespoke','values','peer']
# Preserve check itself. Store one immutable environment per chunk instead
# of allocating a named cell for each exported spelling.
values_one = """
let values () =
  fixed 0 (fun before _ (src,dst) ->
    let bound,v,result = check (fun () -> get before) (get src) in
    put dst result;
    if bound then v else get before)
"""
values_many = """
let values () =
  fixed (Array.make width 0) (fun before _ (src,dst) ->
    let old = get before in
    let mask,v,result = check (Array.get old) (get src) in
    put dst result;
    for i=0 to width-1 do
      if not (has mask i) then v.(i) <- old.(i)
    done;
    v)
"""


def generate(width, js):
    folder = root/directory.parent
    text = (folder/'polished'/('single.ml' if width==1 else 'scope.ml')).read_text()
    text = text.replace('Sys.argv','args').replace('Sys.time()', 'now()')
    text = text[:text.rindex(' )times;')] + ' )times; samples := times)\n'
    start = text.index('let ()=\n assert (Stdlib.List.mem args.(5)')
    end = text.index(' Array.iteri(fun i _->',start)
    first = text[:start]
    loop = text[end:]
    initial = ('(cell(name "export" (-1)) 0) (step get direct)' if width==1 else
               '(Array.map(fun key->cell(Symbol.call(name "export" (-1))key)0)keys) (step read direct)')
    general = '(Hash_trie.empty ~name:(name "context" (-1)) ~depth:1) (step lookup general)'
    encoder = 'x = x' if width==1 else '(key,op) = key*3+op'
    driver = (web_driver if js else native_driver).replace('raw,edits,cuts,packed','program,edits,chunks,owner')
    driver = driver.replace('let space edit ask =','let space edit ask inspect =')
    driver = driver.replace('edit,ask,answer','edit,ask,inspect,answer').replace('edit,ask,ask()', 'edit,ask,inspect,ask()')
    driver = driver.replace('let p,x=edits.(i) in edit p x;', 'change edit i;')
    driver = driver.replace('let p,x=edits.(127) in edit p x;', 'change edit 127;')
    return ((browser if js else native) + first + (folder/'scope_fixed.ml').read_text()
            + (values_one if width==1 else values_many) + """
let samples = ref [||]
let change edit i =
  let p=edits.(i/2) in edit owner.(p) (if i mod 2=0 then p else -1)
""" + driver + f"""
let () =
 let on = ref false in assert (on := true; true);
 if not !on then failwith "assertions disabled";
 set_mode Timing;
 Gc.full_major ();
 let run () =
 let times = Array.make 129 0. in
 let t=now() in
 let edit,ask,inspect=match args.(5) with
 | "fresh" -> fresh ()
 | "peer" -> peer ()
 | "general" -> incremental {general}
 | "bespoke" -> incremental {initial}
 | "fixed-general" -> fixed {general}
 | "fixed-bespoke" -> fixed {initial}
 | "values" -> values ()
 | _ -> assert false in
 if mode="space" then space edit ask inspect else (
""" + loop + """
 in if mode="space" then begin_session run else run ()
let encode """ + encoder + '\n' + finish.replace('if mode="check"', 'if mode="space" then () else if mode="check"'))


def main(width, measure):
    assert width in (1,8) and measure in ('time','space')
    work = root/directory
    work.mkdir(exist_ok=True)
    rules = []
    for name,mode,lib in [('webscope','js','js_of_ocaml'),('nativescope','exe','mtime.clock.os')]:
        (work/(name+'.ml')).write_text(generate(width,mode=='js'))
        rules.append(f'(executable (name {name}) (modules {name}) (modes {mode}) (libraries adapton incremental {lib}))')
    (work/'dune').write_text('\n'.join(rules))
    sp.run(['dune','build','--profile','release',directory/'webscope.bc.js',directory/'nativescope.exe'],cwd=root,check=True)
    folder = root/'_build/default'/directory
    script = (folder/'webscope.bc.js').read_text()
    with sync_playwright() as pw:
        chrome = pw.chromium.launch(executable_path=shutil.which('google-chrome'))
        print('Chrome',chrome.version)
        for seed in (17,42,73):
            def run(env,m,mode,sample=False):
                args = [mode,'50000','9',str(seed),m,str(width)]
                if env=='native':
                    return sp.check_output([folder/'nativescope.exe',*args],text=True).strip()
                return web(chrome,script,args,sample) if mode=='space' else reading(args)
            def reading(args):
                page = chrome.new_page()
                try:
                    page.on('pageerror',lambda e: print('ERROR',e))
                    page.evaluate('s=>{globalThis.benchArgs=s}',' '.join(['scope']+args))
                    page.add_script_tag(content=script)
                    return page.evaluate('globalThis.benchResult')
                finally:
                    page.close()
            ref = run('native','fresh','check')
            for env in ('native','chrome'):
                for m in methods:
                    assert run(env,m,'check')==ref
                print('CHECK',width,seed,env,ref.split(';')[-1][:35])
            if measure=='time':
                for rep in range(len(methods)):
                    for env in (['chrome','native'] if (rep+seed)%2 else ['native','chrome']):
                        for m in methods[rep:]+methods[:rep]:
                            v = list(map(int,run(env,m,'time').split()))
                            assert len(v)==129 and 0<v[0] and v==sorted(v)
                            print('RESULT',width,seed,env,m,rep,v[0],v[-1])
                            print('TRACE',json.dumps([width,seed,rep,env,m,v],separators=(',',':')))
            else:
                for m in methods:
                    a = list(map(int,run('native',m,'space').split()))
                    b = [run('chrome',m,'space') for _ in range(3)]
                    c = [run('chrome',m,'space',True) for _ in range(3)]
                    assert len(a)==5 and min(c)>0
                    print('SPACE',json.dumps([width,seed,m,a,b,c]))
        chrome.close()


if __name__=='__main__':
    main(int(sys.argv[1]),sys.argv[2])
