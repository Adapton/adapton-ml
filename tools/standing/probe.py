"""Matched graph ablations. Only the separate check executable path counts work."""
import json
import sys
import shutil
import subprocess as sp
from statistics import median
from playwright.sync_api import sync_playwright
import run

sizes = '--sizes' in sys.argv
clients = (['peer','small','medium','deferred','large'] if sizes else
           ['peer','forked','prior','standing','shared','previous','deferred'])
cases = [('scope100',100000,8),('reach',100000,8),('scope',50000,8),('single',50000,1)]
seeds = [17,42,73]


def generate(case):
    code = run.driver(case)
    impl = (run.root/'src/standing.ml').read_text().split('module Pending')[0].split('let loop group')[0]
    reusable = impl
    def pinned(sha):
        return sp.check_output(['git','show',sha+':src/standing.ml'],
                               cwd=run.root,text=True).split('module Pending')[0].split('let loop group')[0]
    baseline = pinned('bcc60c1729aa08e4e3ea1860c71d6dba05af018e')
    impl = pinned('1ba40d65c743c3e0a6263c025bfd73a9009a34c0')
    if sizes:
        reusable = reusable.replace('let capacity = 16','let capacity = 4')
    def wrap(name,body):
        return 'module '+name+' = struct\nmodule Engine = Adapton\n'+body+'\nend\n'
    def count(body):
        return (body.replace('j.queued <- true;', 'incr pushes; incr depth; peak:=max !depth !peak; j.queued <- true;')
                .replace('j.queued <- false;', 'decr depth; j.queued <- false;')
                .replace('let spill r j =', 'let spill r j = incr spills;')
                .replace('    buffer.(i) <- buffer.(i-1);','    incr shifts; buffer.(i) <- buffer.(i-1);')
                .replace('         if p.run ()', '         incr fork; if p.run ()')
                .replace('region.count <-','incr jobs; region.count <-')
                .replace('when t.equal old v ->', 'when t.equal old v -> incr stops;')
                .replace('        propagate limit p', '''        (match p.children with
         | [_] -> incr unary
         | _ when limit=max_int -> incr alone
         | _ -> incr frontier);
        propagate limit p'''))
    extra = '''
let pushes, jobs, stops, unary, alone, frontier =
  ref 0,ref 0,ref 0,ref 0,ref 0,ref 0
let fork = ref 0
let depth, peak, spills, shifts = ref 0,ref 0,ref 0,ref 0
let counters = [pushes; jobs; stops; unary; alone; frontier; fork; peak; spills; shifts; depth]
''' + wrap('Before',baseline) + wrap('Forked',impl) + wrap('Measured',count(reusable)) + wrap('Previous',count(impl))
    if sizes:
        for cap in (4,8,32):
            extra += wrap('Cap'+str(cap),reusable.replace('let capacity = 4','let capacity = '+str(cap)))
    adapter = (run.here/'adapters.ml').read_text().split('module Scheduled () = struct')[1]
    a=code.index('let standing () =')
    b=code.index('let ()=',a)
    body=code[a:b]
    assert 'Adapters.Scheduled ()' in body
    variants = [('forked','Forked'),('shared','Forked'),('prior','Before'),('previous','Before'),('deferred','Standing'),
                         ('indexed','Previous'),('counted','Measured')]
    if sizes:
        variants += [('small','Cap4'),('medium','Cap8'),('large','Cap32')]
    for name,backend in variants:
        ad=adapter
        if name in ('deferred','previous','shared','small','medium','large'):
            ad=ad.replace('Standing.observe group (Standing.thunk ~name:(Symbol.text "result") t)',
                          'snd (Standing.observe_export group ~name:(Symbol.text "result") t)')
            assert 'observe_export' in ad
        extra += 'module V'+name+' () = struct'+ad.replace('Standing.',backend+'.')+'\n'
        extra += body.replace('let standing ()','let probe_'+name+' ()').replace('Adapters.Scheduled ()','V'+name+' ()')
    code = code[:b]+extra+code[b:]
    choices=''.join(';"'+name+'"' for name,_ in variants)
    branches=''.join(' | "'+name+'"->probe_'+name+'()' for name,_ in variants)
    code=code.replace(';"standing"]',';"standing"'+choices+']')
    code=code.replace('let edit,ask,inspect=', 'let edit,ask,inspect=match ordinary with'+branches+' | _ -> ')
    code = code.replace('  let line=edits.(max 0 (i-1)/2)', '''  if i=1 then Stdlib.List.iter (fun v -> v:=0) counters;
  let line=edits.((max 0 (i-1)/2) mod 64)''')
    code = code.replace('Array.make 129 0.', 'Array.make (if mode="check" then 129 else 1153) 0.')
    code = code.replace('Array.make(2*Array.length edits+1)0.', 'Array.make (if mode="check" then 129 else 1153) 0.')
    code = code.replace('ints (Array.of_list !calls)', 'ints (Array.of_list (Stdlib.List.map (!) counters))')
    assert '1153' in code and 'mod 64' in code
    code=code.replace('let counters =', '''let peer_counts () =
  let open I.State in
  [num_nodes_recomputed t; num_nodes_changed t;
   num_nodes_recomputed_directly_because_one_child t;
   num_nodes_recomputed_directly_because_min_height t; num_stabilizes t]
let opening = ref []
let counters =''')
    code=code.replace('  if i=1 then Stdlib.List.iter (fun v -> v:=0) counters;',
                      '  if i=1 && mode="check" then (opening:=peer_counts (); Stdlib.List.iter (fun v -> v:=0) counters);')
    code=code.replace('ints (Array.of_list (Stdlib.List.map (!) counters))',
                      'ints (Array.of_list (if ordinary="peer" then Stdlib.List.map2 (-) (peer_counts ()) !opening else Stdlib.List.map (!) counters))')
    code=code.replace('let opening = ref []','let opening = ref []\nlet bytes = ref 0.')
    code=code.replace('  let line=edits.', '  let start_bytes=if mode="check" then allocation () else 0. in\n  let line=edits.')
    code=code.replace('  ask();if mode="check" then', '  ask();if mode="check" && i>0 then bytes:= !bytes +. (allocation () -. start_bytes);if mode="check" then')
    code=code.replace('^"#"^ints (Array.of_list (if ordinary=', '^"#"^string_of_int (int_of_float !bytes)^"#"^ints (Array.of_list (if ordinary=')
    assert 'int_of_float !bytes' in code and 'bytes:=' in code
    return code


def main():
    run.native += 'let allocation () = Gc.allocated_bytes ()\n'
    run.browser += 'let allocation () = 0.\n'
    folder = run.build(True,generate)
    with sync_playwright() as pw:
        chrome = pw.chromium.launch(executable_path=shutil.which('google-chrome'))
        for case,n,width in cases:
            exe = 'single' if width==1 else 'scope'
            js = (folder/f'chrome{exe}.bc.js').read_text()
            reference = {}
            for runtime in ['chrome','native']:
                for seed in seeds:
                    def sample(client,mode):
                        args=[mode,str(n),'9',str(seed),client,str(width),case]
                        if runtime=='native':
                            return sp.check_output([folder/f'native{exe}.exe',*args],text=True).strip()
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
                    allocated={}
                    for k in clients+['indexed','counted']:
                        sig,mem,stats=sample(k,'check').split('#')
                        allocated[k]=int(mem)
                        assert reference.setdefault(seed,sig)==sig
                        if k=='indexed':
                            bitmap=list(map(int,stats.split(',')))
                        if k=='peer':
                            peer=list(map(int,stats.split(',')))
                            assert peer[-1]==128
                    program,cuts,edits=[list(map(int,x.split(','))) for x in sig.split(';')]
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
                        assert edits==sorted(candidates,key=lambda j:(-candidates[j],j))[:64]
                    counters=list(map(int,stats.split(',')))
                    assert bitmap[:8]==counters[:8] and counters[1]==peer[0]
                    assert counters[-1]==bitmap[-1]==0
                    if runtime=='native':
                        print('ALLOC',json.dumps([case,seed,allocated]),flush=True)
                    assert bitmap[2]==counters[2]==peer[0]-peer[1]
                    assert counters[0]+sum(counters[3:7])==counters[1]
                    print('WORK',case,runtime,seed,edits[0],len(cuts),*counters[:-1],*peer,flush=True)
                    results={k:[] for k in clients}
                    for i in range(len(clients)):
                        for k in clients[i:]+clients[:i]:
                            ts=list(map(int,sample(k,'time').split()))
                            assert len(ts)==1153 and ts==sorted(ts) and ts[0]>0
                            results[k].append([ts[0],ts[128]-ts[0],ts[-1]-ts[128]])
                    print('PROBE',json.dumps([case,runtime,seed,results]),flush=True)
                    for k,rows in results.items():
                        print(k,[median(xs) for xs in zip(*rows)])
        chrome.close()


if __name__=='__main__':
    main()
