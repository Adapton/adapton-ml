"""Matched graph ablations. Only the separate check executable path counts work."""
import json
import shutil
import subprocess as sp
from statistics import median
from playwright.sync_api import sync_playwright
import run

clients = ['peer','standing','local','deferred','periodic']
cases = [('scope100',100000,8),('reach',100000,8),('scope',50000,8),('single',50000,1)]
seeds = [17,42,73]


def generate(case):
    code = run.driver(case)
    impl = (run.root/'src/standing.ml').read_text().split('module Pending')[0]
    indexed = (impl.replace('let bits = r.ready.', 'incr probes; let bits = r.ready.')
               .replace('let i = (!word', 'incr occupied; let i = (!word')
               .replace('region.count <-', 'incr jobs; region.count <-'))
    # Rebuild the old dense scheduler for a matched control in the same binary.
    # Neither timing path executes the counter-instrumented version.
    impl = impl.replace('    if r.buckets.(j.rank) = [] then mark r j.rank;\n', '')
    impl = impl.replace('  r.ready <- Array.make (1 + (height lsr 4)) 0','  r.ready <- [||]')
    a,b = impl.index('let drain r ='),impl.index('let settle r result =')
    impl = impl[:a]+'''let drain r =
  let i = ref 0 in
  while !i <= r.high do
    let jobs = r.buckets.(!i) in
    r.buckets.(!i) <- [];
    Stdlib.List.iter run_job jobs;
    incr i
  done;
  r.high <- -1

''' + impl[b:]
    assert 'then mark r j.rank' not in impl and 'incr probes' in indexed
    def wrap(name,body):
        return 'module '+name+' = struct\nmodule Engine = Adapton\n'+body+'\nend\n'
    counted = (impl.replace('let enqueue j =','let enqueue j = incr attempts;')
               .replace('j.queued <- true;', 'incr pushes; j.queued <- true;')
               .replace('region.count <-','incr jobs; region.count <-')
               .replace('when t.equal old v -> ()','when t.equal old v -> incr stops')
               .replace('let jobs = r.buckets.', 'incr scans; let jobs = r.buckets.')
               .replace('r.buckets.(!i) <- [];','if jobs=[] then incr empty; r.buckets.(!i) <- [];')
               .replace('Engine.put r.clock r.epoch','(incr writes; Engine.put r.clock r.epoch)')
               .replace('ignore (Engine.get r.clock)','(incr reads; ignore (Engine.get r.clock))'))
    extra = '''
let attempts, pushes, jobs, stops, scans, empty, writes, reads =
  ref 0,ref 0,ref 0,ref 0,ref 0,ref 0,ref 0,ref 0
let probes, occupied = ref 0, ref 0
let counters = [attempts; pushes; jobs; stops; scans; empty; writes; reads; probes; occupied]
''' + wrap('Measured',counted) + wrap('Dense',impl) + wrap('Indexed',indexed)
    adapter = (run.here/'adapters.ml').read_text().split('module Scheduled () = struct')[1]
    a=code.index('let standing () =')
    b=code.index('let ()=',a)
    body=code[a:b]
    assert 'Adapters.Scheduled ()' in body
    for name,backend,local in [('local','Standing',True),('deferred','Standing',False),('periodic','Standing',False),('scan','Dense',False),
                               ('direct','Dense',True),('indexed','Indexed',False),('counted','Measured',False)]:
        ad=adapter
        if local:
            ad=ad.replace('Standing.observe group (Standing.thunk ~name:(Symbol.text "result") t)',
                          'Standing.observe_local group t')
            assert 'observe_local' in ad
        if name in ('deferred','periodic'):
            frequency = 'true' if name=='periodic' else 'false'
            ad=ad[:ad.index('  let observe t =')]+f'''
  let demand = ref (-1)
  let observe t = Standing.observe_export group ~name:(Symbol.text "result") t
  let stabilize () = incr demand; Standing.stabilize group
  module Observer = struct
    let value_exn (root,o) =
      let v = Standing.value o in
      if {frequency} && !demand mod 16 = 0 then force root else v
  end
end
'''
        extra += 'module V'+name+' () = struct'+ad.replace('Standing.',backend+'.')+'\n'
        extra += body.replace('let standing ()','let probe_'+name+' ()').replace('Adapters.Scheduled ()','V'+name+' ()')
    code = code[:b]+extra+code[b:]
    code = code.replace(';"standing"]',';"standing";"deferred";"periodic";"scan";"direct";"local";"indexed";"counted"]')
    code = code.replace('let edit,ask,inspect=', '''let edit,ask,inspect=match ordinary with
 | "deferred"->probe_deferred() | "periodic"->probe_periodic()\n | "scan"->probe_scan() | "local"->probe_local() | "direct"->probe_direct() | "indexed"->probe_indexed() | "counted"->probe_counted()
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
    return code


def main():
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
                    for k in clients+['indexed','counted']:
                        sig,stats=sample(k,'check').split('#')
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
                    assert counters[1]==counters[2] and counters[6:8]==[128,128]
                    assert bitmap[2]==counters[2] and bitmap[-1]==counters[4]-counters[5] > 0
                    print('WORK',case,runtime,seed,edits[0],len(cuts),*counters[:8],*bitmap[-2:],*peer,flush=True)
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
