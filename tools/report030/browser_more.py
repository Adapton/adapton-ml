"""Run the existing Report 030 clients in separate Chrome pages."""
import json
from pathlib import Path
import shutil
import subprocess as sp
import sys

folder = Path(__file__).resolve().parent
settings = dict(reverse=('reverse',50000,128), A=('matrix',256,32), B=('matrix',256,32),
                uniform=('quad',100000,128), clustered=('quad',100000,128),
                gaussian=('hull',50000,32), disk=('hull',50000,32))
prelude = """
let () = let enabled = ref false in assert (enabled:=true; true);
  if not !enabled then failwith "assertions required"
let stamp () = Int64.of_float (now () *. 1e9)
let emit_samples a = publish (String.concat " " (Array.to_list (Array.map Int64.to_string a)))
let schedule = ref ""
let remember ids = schedule := String.concat "," (Array.to_list (Array.map string_of_int ids))
"""


def code(kind):
    if kind in ('quad','matrix'):
        replay = (folder/'blocks/replay.ml').read_text().replace('Mtime_clock.elapsed_ns','stamp')
        replay = replay.replace('Array.iter (Printf.printf "%Ld ") times;\n  print_newline ()',
                                'if check then publish !schedule else emit_samples times')
        s = 'module Replay = struct\n'+replay+'\nend\n'+(folder/f'blocks/{kind}.ml').read_text()
        if kind == 'quad':
            s = s.replace(' let clock=start () in',' if check then remember schedule;\n let clock=start () in')
        else:
            s = s.replace(' run clock 32 edit', ' if check then remember (Array.map (fun (r,c,_)->r*n+c) edits);\n run clock 32 edit')
    elif kind == 'reverse':
        s = (folder/'polished/reversal.ml').read_text().replace('Sys.time()', 'now()')
        # Preserve unsigned low 32 bits before taking the modulus in JS.
        s = s.replace('Random.generate_random_input seed n','generate seed n')
        s = """let generate seed n =
 let state=ref (Int64.of_int seed) in
 Array.init n (fun i ->
   state:=Int64.rem (Int64.logand (Int64.mul !state 48271L) 0xffffffffL) 0x7fffffffL;
   i+1, Int64.to_int !state mod (n*137))
""" + s
        s = s[:s.index(' if mode="time" then (')]+"""
 if mode="check" then (remember positions; publish !schedule)
 else emit_samples (Array.map (fun us -> Int64.of_float (us *. 1000.)) times)
""" + s[s.rindex('let () ='):]
    else:
        s = (folder/'quickhull/hull.ml').read_text()
        # The two bounded distributions have |coordinates| <= 7e8.
        # 2*(1.4e9)^2 fits signed int64. No circle inputs.
        s = s[:s.index('external orient')]+"""let orient x y i j k =
 let d a b = Int64.sub (Int64.of_int a.(b)) (Int64.of_int a.(i)) in
 Int64.compare (Int64.mul (d x j) (d y k)) (Int64.mul (d y j) (d x k))
""" + s[s.index('let ()=',s.index('external orient')):]
        s = s.replace('let now=Mtime_clock.elapsed_ns in','let now=stamp in\n   let samples=ref [] in')
        s = s.replace('else Printf.printf "%Ld " !total in','else samples := !total :: !samples in')
        s = s[:s.index('   if mode="check" then Printf.printf')]+"""   if mode="check" then (remember picks; publish !schedule)
   else emit_samples (Array.of_list (L.rev !samples)) in
""" + s[s.index(' assert(mode="check"'):]
    return prelude+s.replace('Sys.argv','args')


def main(case, methods=None, generator=code):
    from browser import browser, directory, root, sync_playwright
    kind,n,steps = settings[case]
    methods = methods or ['adapton','peer'] + (['structural'] if kind=='quad' else [])
    work = root/directory
    work.mkdir(exist_ok=True)
    (work/'webmore.ml').write_text(browser+generator(kind))
    (work/'dune').write_text('(executable (name webmore) (modes js) (libraries adapton incremental js_of_ocaml))')
    target = directory/'webmore.bc.js'
    sp.run(['dune','build','--profile','release',str(target)],cwd=root,check=True)
    script = (root/'_build/default'/target).read_text()
    with sync_playwright() as pw:
        chrome = pw.chromium.launch(executable_path=shutil.which('google-chrome'))
        print('Chrome',chrome.version)

        def run(m,mode):
            args = [seed,n,case,m,mode]
            if kind=='reverse':
                args = [mode,n,seed,0,m]
            if kind=='hull':
                args = [seed,n,case,7,'isolate' if m=='adapton' else 'ordinary',mode,'pivot','ordinary','pivot']
            page = chrome.new_page()
            try:
                page.on('pageerror',lambda e: print('ERROR',e))
                page.evaluate('s=>{globalThis.benchArgs=s}', ' '.join(map(str,['bench']+args)))
                page.set_default_timeout(240000)
                page.add_script_tag(content=script)
                result = page.evaluate('globalThis.benchResult')
                assert result,(case,seed,m,mode)
                return result
            finally:
                page.close()

        for seed in (12345,12346,12347):
            key = [case,n,seed]
            schedules = [run(m,'check') for m in methods]
            assert len(set(schedules))==1
            ids = list(map(int,schedules[0].split(',')))
            assert len(ids)==steps//2
            print('CHECK',json.dumps(key+[ids],separators=(',',':')))
            for r in range(2*len(methods)):
                pos = (r+seed)%len(methods)
                for m in methods[pos:]+methods[:pos]:
                    v = list(map(int,run(m,'time').split()))
                    assert len(v)==steps+1 and v==sorted(v) and v[0]>0
                    print('WEB',json.dumps(key+[r,m,v],separators=(',',':')))
        chrome.close()


if __name__ == '__main__':
    main(sys.argv[1])
