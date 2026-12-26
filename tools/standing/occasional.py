"""Compare fixed Standing with a named ordinary reader to JSI on the same tree."""
import json
import shutil
import subprocess as sp
import sys
from playwright.sync_api import sync_playwright
import run

cases = {'scope100':(100000,8),'reach':(100000,8),'scope':(50000,8),'single':(50000,1)}
clients = [(engine,str(period)) for period in (0,9,33) for engine in ('peer','standing')]

def generate(case):
    code = run.driver(case)
    ad = (run.here/'adapters.ml').read_text().split('module Scheduled () = struct')[1]
    ad = ad.replace('Standing.observe group (Standing.thunk ~name:(Symbol.text "result") t)',
                    'Standing.observe_export group ~name:(Symbol.text "result") t')
    ad = ad.replace('let value_exn = Standing.value','let value_exn (_,obs) = Standing.value obs')
    a = code.index('let peer () =')
    b = code.index('let standing () =',a)
    c = code.index('let ()=',b)
    code = code[:a]+'''module Mixed () = struct'''+ad+'''
let period = int_of_string args.(8)
let panel = ref (fun () -> failwith "missing panel")
let editor = ref (fun () -> failwith "missing editor")
let checksum = ref 0
let rec count t a b j = match t with
 | Leaf r -> Array.fold_left (fun acc x -> if x<0 then acc+1 else acc) 0 r
 | Pair(l,r) -> let mid=(a+b)/2 in
   if j<mid then count l a mid j else count r mid b j
''' + code[a:b].replace('  edit,ask,inspect','''  editor := (fun () -> I.Observer.value_exn root);
  panel := !editor;
  edit,ask,inspect''',1) + code[b:c].replace('Adapters.Scheduled ()','Mixed ()').replace('  edit,ask,inspect','''  editor := (fun () -> I.Observer.value_exn root);
  let ordinary_panel = thunk (Symbol.text "panel") (fun () -> force (fst root)) () in
  panel := (fun () -> force ordinary_panel);
  edit,ask,inspect''') + code[c:]
    code = code.replace('Array.make 129 0.', 'Array.make 1153 0.').replace('Array.make(2*Array.length edits+1)0.', 'Array.make 1153 0.')
    code = code.replace('edits.(max 0 (i-1)/2)', 'edits.((max 0 (i-1)/2) mod 64)')
    # Ordinary trace repair can retain a structurally equal tree after undo.
    code = code.replace('  ask();if mode="check" then','''  ask();
  if period>0 && i mod period=0 then (
    let answer= !panel () in
    if mode="check" then assert(answer = !editor ());
    checksum := !checksum + count answer 0 m owner.(line));
  if mode="check" then''')
    code = code.replace('let () =\n  let ints', 'let emit = publish\nlet publish s = emit (string_of_int !checksum ^ ":" ^ s)\nlet () =\n  let ints')
    assert code.count('editor :=')==2 and '1153' in code and 'mod 64' in code and 'let emit' in code and 'period>0' in code
    return code

def main(case):
    n,width=cases[case]
    exe='single' if width==1 else 'scope'
    folder=run.build(True,generate)
    js=(folder/f'chrome{exe}.bc.js').read_text()
    with sync_playwright() as pw:
        chrome=pw.chromium.launch(executable_path=shutil.which('google-chrome'))
        for seed in (17,42,73):
            ref=None
            totals={}
            for runtime in ('chrome','native'):
                def sample(client,mode):
                    engine,period=client
                    args=[mode,str(n),'9',str(seed),engine,str(width),case,period]
                    if runtime=='native':
                        result=sp.check_output([folder/f'native{exe}.exe',*args],text=True).strip()
                    else:
                        page=chrome.new_page()
                        try:
                            errors=[]
                            page.on('pageerror',lambda e: errors.append(str(e)))
                            page.evaluate('x=>{globalThis.benchArgs=x}', ' '.join([case]+args))
                            page.add_script_tag(content=js)
                            result=page.evaluate('globalThis.benchResult')
                            assert result and not errors,errors
                        finally:
                            page.close()
                    total,data=result.split(':',1)
                    assert totals.setdefault(period,int(total))==int(total)
                    return data
                for client in clients:
                    sig=sample(client,'check').split('#')[0]
                    if ref is None:
                        ref=sig
                    assert ref==sig
                print('VERIFIED',case,runtime,seed,totals,flush=True)
                for i in range(len(clients)):
                    for client in clients[i:]+clients[:i]:
                        t=list(map(int,sample(client,'time').split()))
                        assert len(t)==1153 and t==sorted(t) and t[0]>0
                        print('PANEL',json.dumps([case,runtime,seed,i,*client,t[0],t[128]-t[0],t[-1]-t[128]]),flush=True)
        chrome.close()

if __name__=='__main__':
    main(sys.argv[1])
