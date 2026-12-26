"""Matched graph ablations. Only the separate check executable path counts work."""
import json
import shutil
import subprocess as sp
from statistics import median
from playwright.sync_api import sync_playwright
import run

clients = ['peer','prior','forked','standing','previous','shared','deferred']
cases = [('scope100',100000,8),('reach',100000,8),('scope',50000,8),('single',50000,1)]
seeds = [17,42,73]


def generate(case):
    code = run.driver(case)
    impl = (run.root/'src/standing.ml').read_text().split('module Pending')[0]
    reusable = impl
    # Rebuild the list representation for both dispatch controls.
    impl = (impl.replace('buckets : job option array','buckets : job list array')
            .replace('Array.make (height+1) None;','Array.make (height+1) [];')
            .replace('let rec job = {region; entry=Some job; next=None;', 'let job = {region;')
            .replace('if rest <> None then -1','if rest <> [] then -1')
            .replace('r.buckets.(i) <- None;', 'r.buckets.(i) <- [];'))
    impl = impl[:impl.index('  (* A job belongs')] + impl[impl.index('  mutable run :'):]
    impl = impl[:impl.index('    j.next <- r.buckets')] + '''    if r.buckets.(j.rank) = [] then mark r j.rank;
    r.buckets.(j.rank) <- j :: r.buckets.(j.rank);
''' + impl[impl.index('    r.high <- max'):]
    impl = impl[:impl.index('  | None -> ()',impl.index('let rec run_bucket'))] + '''  | [] -> ()
  | j :: rest ->
''' + impl[impl.index('      j.queued <- false;'):]
    # Restore the previous sole-consumer rule and original edge wiring.
    a,b=impl.index('(* At a fork'),impl.index('let rec propagate limit')
    baseline=impl[:a]+'''(* The only consumer can bypass the queue if it has no other input
   or if its height is known to be safe. Keep the original frontier
   through a direct chain: skipping a unary node does not make a join
   safe while a sibling is still pending. Fan-out uses normal enqueue. *)
'''+impl[b:]
    a,b=baseline.index('    | [] -> ()',baseline.index('let rec propagate')),baseline.index('let rec run_bucket')
    baseline=baseline[:a]+'    | parents -> Stdlib.List.iter enqueue parents\n\n'+baseline[b:]
    baseline=baseline[:baseline.index('(* Register each parent')]+baseline[baseline.index('let seal result ='):]
    for fn in ['activate','wire']:
        baseline=baseline.replace(f'      Stdlib.List.iter {fn} j.children;\n      link j',
            f'''      Stdlib.List.iter (fun child ->
        child.parents <- j :: child.parents;
        {fn} child) j.children''')
    def wrap(name,body):
        return 'module '+name+' = struct\nmodule Engine = Adapton\n'+body+'\nend\n'
    def count(body):
        return (body.replace('j.queued <- true;', 'incr pushes; j.queued <- true;')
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
let counters = [pushes; jobs; stops; unary; alone; frontier; fork]
''' + wrap('Before',baseline) + wrap('Forked',impl) + wrap('Measured',count(reusable)) + wrap('Previous',count(impl))
    adapter = (run.here/'adapters.ml').read_text().split('module Scheduled () = struct')[1]
    a=code.index('let standing () =')
    b=code.index('let ()=',a)
    body=code[a:b]
    assert 'Adapters.Scheduled ()' in body
    for name,backend in [('forked','Forked'),('shared','Forked'),('prior','Before'),('previous','Before'),('deferred','Standing'),
                         ('indexed','Previous'),('counted','Measured')]:
        ad=adapter
        if name in ('deferred','previous','shared'):
            ad=ad.replace('Standing.observe group (Standing.thunk ~name:(Symbol.text "result") t)',
                          'snd (Standing.observe_export group ~name:(Symbol.text "result") t)')
            assert 'observe_export' in ad
        extra += 'module V'+name+' () = struct'+ad.replace('Standing.',backend+'.')+'\n'
        extra += body.replace('let standing ()','let probe_'+name+' ()').replace('Adapters.Scheduled ()','V'+name+' ()')
    code = code[:b]+extra+code[b:]
    code = code.replace(';"standing"]',';"standing";"forked";"shared";"deferred";"prior";"previous";"indexed";"counted"]')
    code = code.replace('let edit,ask,inspect=', '''let edit,ask,inspect=match ordinary with
 | "forked"->probe_forked() | "shared"->probe_shared()
 | "deferred"->probe_deferred() | "prior"->probe_prior() | "previous"->probe_previous()
 | "indexed"->probe_indexed() | "counted"->probe_counted()
 | _ -> ''')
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
                    assert bitmap==counters and counters[1]==peer[0]
                    if runtime=='native':
                        print('ALLOC',json.dumps([case,seed,allocated]),flush=True)
                    assert bitmap[2]==counters[2]==peer[0]-peer[1]
                    assert counters[0]+sum(counters[3:])==counters[1]
                    print('WORK',case,runtime,seed,edits[0],len(cuts),*counters,*peer,flush=True)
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
