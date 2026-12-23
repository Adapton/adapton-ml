"""Separate space passes for the Report 030 matched prefix comparison."""
import json
import shutil
import subprocess as sp
import sys
from playwright.sync_api import sync_playwright
from browser_sort import browser, native, root, directory
from browser_variants import source

methods = ['adapton', 'structural', 'fixed', 'fast', 'peer-fast']
# Return to the JS event loop before collecting. Keep the input, current
# answer, editor and demand closures alive at every measured checkpoint.
web_driver = """
let register name f =
 J.Unsafe.set J.Unsafe.global name (J.wrap_callback (fun _ -> f ()))
let hold x = J.Unsafe.set J.Unsafe.global "held" x
let begin_session run =
 hold (raw,edits,cuts,packed);
 register "openGraph" run
let space edit ask =
 let demand () = hold (raw,edits,cuts,packed,edit,ask,ask()) in
 demand ();
 register "repairGraph" (fun () ->
   for i=0 to 127 do
     let p,x=edits.(i) in edit p x; demand ()
   done)
"""
native_driver = """
let live () =
 Gc.full_major ();
 (Gc.stat ()).live_words * (Sys.word_size / 8)
let initial = ref 0.
let base = ref 0
let begin_session run =
 base := live ();
 initial := Gc.allocated_bytes ();
 run ()
let space edit ask =
 let checkpoint () =
   let answer = ask () in
   let allocated = Gc.allocated_bytes () -. !initial in
   let heap = live () in
   ignore (Sys.opaque_identity (raw,edits,cuts,packed,edit,ask,answer));
   heap,allocated in
 let first,a = checkpoint () in
 for i=0 to 126 do
   let p,x=edits.(i) in edit p x; ignore (Sys.opaque_identity (ask ()))
 done;
 let p,x=edits.(127) in edit p x;
 let last,b = checkpoint () in
 Printf.printf "%d %d %d %.0f %.0f" !base first last a b
"""


def generate(web):
    s = source()
    driver = web_driver if web else native_driver
    s = s.replace('let trial edit ask inspect =', driver + '''
let trial edit ask inspect =
 if not checking then space edit ask else''')
    dispatch = 'let ()=match args.(3)with'
    assert s.count(dispatch)==1
    return (browser if web else native) + s.replace(dispatch, '''
let () =
 let run () = match args.(3)with''') + '''
 in if checking then run () else begin_session run
'''


def build():
    work = root/directory
    work.mkdir(exist_ok=True)
    rules = []
    for name,mode,lib in [('webspace','js','js_of_ocaml'),('nativespace','exe','mtime.clock.os')]:
        (work/(name+'.ml')).write_text(generate(mode=='js'))
        rules.append(f'(executable (name {name}) (modules {name}) (modes {mode}) (libraries adapton incremental {lib}))')
    (work/'dune').write_text('\n'.join(rules))
    sp.run(['dune','build','--profile','release',directory/'webspace.bc.js',directory/'nativespace.exe'],cwd=root,check=True)
    return root/'_build/default'/directory


def web(chrome, script, args, sample=False):
    page = chrome.new_page()
    errors = []
    page.on('pageerror',lambda err: errors.append(str(err)))
    try:
        page.evaluate('s=>{globalThis.benchArgs=s}', ' '.join(['sort']+args))
        page.add_script_tag(content=script)
        assert not errors, errors
        if args[-1]=='check':
            return page.evaluate('globalThis.benchResult')
        session = page.context.new_cdp_session(page)
        def heap():
            session.send('HeapProfiler.collectGarbage')
            return session.send('Runtime.getHeapUsage')['usedSize']
        base = heap()
        if sample:
            session.send('HeapProfiler.startSampling',dict(samplingInterval=4096,
                includeObjectsCollectedByMajorGC=True,includeObjectsCollectedByMinorGC=True))
        page.evaluate('()=>globalThis.openGraph(0)')
        if not sample:
            first = heap()
        page.evaluate('()=>globalThis.repairGraph(0)')
        assert not errors, errors
        if sample:
            profile = session.send('HeapProfiler.stopSampling')['profile']
            return sum(x['size'] for x in profile['samples'])
        return [base,first,heap()]
    finally:
        page.close()


def main(demand):
    assert demand in ('10','25')
    folder = build()
    script = (folder/'webspace.bc.js').read_text()
    def run(args):
        return sp.check_output([folder/'nativespace.exe', *args],text=True).strip()
    with sync_playwright() as pw:
        chrome = pw.chromium.launch(executable_path=shutil.which('google-chrome'))
        print('Chrome',chrome.version)
        for seed in range(12345,12348):
            args = [str(seed),demand]
            reference = run(args+['adapton','check']).split('|')[1]
            for m in methods:
                check = args+[m,'check']
                assert run(check).split('|')[1]==reference
                assert web(chrome,script,check).split('|')[1]==reference
            print('CHECKSPACE',demand,seed,reference.split(';')[-129:-127])
            for m in methods:
                trial = args+[m,'space']
                native_bytes = list(map(int,run(trial).split()))
                live = [web(chrome,script,trial) for _ in range(3)]
                sampled = [web(chrome,script,trial,True) for _ in range(3)]
                assert len(native_bytes)==5 and min(sampled)>0
                print('SPACE',json.dumps([demand,seed,m,native_bytes,live,sampled]))
        chrome.close()


if __name__ == '__main__':
    main(sys.argv[1])
