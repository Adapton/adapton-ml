"""Time the same 128 edits after opening, after themselves and after other edits."""
import json
import shutil
import subprocess as sp
import sys
from playwright.sync_api import sync_playwright
import run

clients = ['peer','standing','once','deferred']

def generate(case):
    code = run.driver(case)
    if case != 'scope':
        return code
    adapter = (run.here/'adapters.ml').read_text().split('module Scheduled () = struct')[1]
    a = code.index('let standing () =')
    b = code.index('let ()=',a)
    body = code[a:b]
    original = 'Standing.observe group (Standing.thunk ~name:(Symbol.text "result") t)'
    assert original in adapter
    extra = ''
    for name in ('once','deferred'):
        if name == 'once':
            ad = adapter.replace(original,'Standing.thunk ~name:(Symbol.text "result") t')
            ad = ad.replace('  let group = Standing.group ()','').replace('Standing.stabilize group','()').replace('Standing.value end','force end')
        else:
            ad = adapter.replace(original,'snd (Standing.observe_export group ~name:(Symbol.text "result") t)')
        extra += 'module V'+name+' () = struct'+ad+'\n'
        extra += body.replace('let standing ()','let '+name+' ()').replace('Adapters.Scheduled ()','V'+name+' ()')
    code = code[:b]+extra+code[b:]
    code = code.replace(';"standing"]',';"standing";"once";"deferred"]')
    code = code.replace('| "standing"->standing()', '| "standing"->standing() | "once"->once() | "deferred"->deferred()')
    code = code.replace('let check read', '''let edits =
 let blocked=Array.make n false in
 Array.iter (fun i -> blocked.(i)<-true) edits;
 let rec other () =
  let i=candidates.(rand(Array.length candidates)) in
  if blocked.(i) then other () else i in
 Array.append edits (Array.init 64 (fun _ -> other ()))
let check read''')
    code = code.replace('let times=Array.make 129 0.', 'let times=Array.make 1153 0.')
    code = code.replace('let line=edits.(max 0 (i-1)/2)', '''let offset=if args.(8)="other" && i<=1024 then 64 else 0 in
  let line=edits.(offset + ((max 0 (i-1)/2) mod 64))''')
    assert 'let offset=' in code and 'Array.append edits' in code and '1153' in code
    return code

def main(case):
    assert case in ('scope100','reach')
    folder = run.build(True,generate)
    js = (folder/'chromescope.bc.js').read_text()
    with sync_playwright() as pw:
        chrome = pw.chromium.launch(executable_path=shutil.which('google-chrome'))
        for seed in [17,42,73]:
            ref = None
            for runtime in ['chrome','native']:
                def sample(client,path,mode):
                    args=[mode,'100000','9',str(seed),client,'8',case,path]
                    if runtime=='native':
                        return sp.check_output([folder/'nativescope.exe',*args],text=True).strip()
                    page=chrome.new_page()
                    try:
                        errors=[]
                        page.on('pageerror',lambda e: errors.append(str(e)))
                        page.evaluate('x=>{globalThis.benchArgs=x}', ' '.join([case]+args))
                        page.add_script_tag(content=js)
                        result=page.evaluate('globalThis.benchResult')
                        assert result and not errors,errors
                        return result
                    finally:
                        page.close()
                paths=['same','other']
                for k in clients:
                    for path in paths:
                        sig=sample(k,path,'check').split('#')[0]
                        if ref is None:
                            ref=sig
                        assert sig==ref
                program,cuts,edits=[list(map(int,x.split(','))) for x in ref.split(';')]
                assert len(edits)==128 and not set(edits[:64]).intersection(edits[64:])
                if case=='reach':
                    first=set(cuts)
                    last,candidates={},{}
                    for i,x in enumerate(program):
                        if i in first:
                            start=i
                        key,op=divmod(x,3)
                        if op:
                            last[key]=i
                            if i>=8:
                                candidates[i]=0
                        elif 8<=last[key]<start:
                            candidates[last[key]]+=1
                    assert edits==sorted(candidates,key=lambda j:(-candidates[j],j))[:128]
                print('CHECK',case,runtime,seed,*edits,flush=True)
                for i in range(8):
                    for path in (paths if i<4 else paths[::-1]):
                        j=i%4
                        for k in clients[j:]+clients[:j]:
                            t=list(map(int,sample(k,path,'time').split()))
                            assert len(t)==1153 and t==sorted(t) and t[0]>0
                            blocks=[t[b+128]-t[b] for b in range(0,1152,128)]
                            print('BLOCK',json.dumps([case,runtime,seed,path,i,k,t[0],blocks]),flush=True)
        chrome.close()

if __name__=='__main__':
    main(sys.argv[1])
