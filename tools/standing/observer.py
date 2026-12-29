"""Compare matched scope graphs before/after observer changes, including JSI."""
import json
import shutil
import subprocess as sp
import sys
from playwright.sync_api import sync_playwright
import boundary
import occasional
import run

before = '704f8df89d41eaabf06328a29cf3dfe2510432d3'
routes = ['peer','prior','priorpanel','local','direct']
periods = ['9','33']

def source(old):
    if old:
        return sp.check_output(['git','show',before+':src/standing.ml'],cwd=run.root,text=True)
    return (run.root/'src/standing.ml').read_text()

def instrument(s):
    # Count the reader entry even when History records an action before arming.
    start = s.index('let observe_reader group result =')
    end = s.index('let observe_export',start)
    reader = s[start:end]
    hook = 'let read () ='
    assert reader.count(hook) == 1, 'Standing reader instrumentation drifted'
    s = s[:start]+reader.replace(hook,hook+' incr panels;')+s[end:]
    return (s.replace('let check r =','let check r = incr checks;')
            .replace('let outside g =','let outside g = incr outside_calls;')
            .replace('let stabilize group =','let stabilize group = incr batches;')
            .replace('let value obs =','let value obs = incr reads;')
            .replace('Engine.put r.clock r.epoch;', 'incr signals; Engine.put r.clock r.epoch;')
            .replace('j.queued <- true;', 'incr pushed; j.queued <- true;')
            .replace('region.count <- region.count+1;', 'incr jobs; region.count <- region.count+1;')
            .replace('t.cached <- Some v;', 'incr changes; t.cached <- Some v;')
            .replace('when t.equal old v ->', 'when (incr calls_eq; t.equal old v) ->')
            .replace('Some eq -> eq old v','Some eq -> incr calls_eq; eq old v')
            .replace('Stdlib.List.rev group.roots','(incr reversals; Stdlib.List.rev group.roots)')
            .replace('    drain r;', '    incr drains; drain r;'))

def generate(case):
    s=boundary.generate(case)
    adapters=s[s.index('module Mixed ()'):s.index('let period =')]+s[s.index('module Direct ()'):s.index('let via_export')]
    clients=s[s.index('let via_direct'):s.index('let ()=',s.index('let via_direct'))]
    assert clients.count('editor :=')==2
    extra='''
let jobs,changes,pushed,checks,outside_calls,batches,reads,panels,signals,calls_eq,reversals,drains =
 ref 0,ref 0,ref 0,ref 0,ref 0,ref 0,ref 0,ref 0,ref 0,ref 0,ref 0,ref 0
let stats=[jobs;changes;pushed;checks;outside_calls;batches;reads;panels;signals;calls_eq;reversals;drains]
let counts () =
 if ordinary="peer" then (
   let open I.State in
   [num_nodes_recomputed t;num_nodes_changed t;num_stabilizes t])
 else Stdlib.List.map (!) stats
let start_counts=ref []
'''
    names=[]
    for old,count,mod,local,panel in [(True,False,'Prior','prior','priorpanel'),
                                      (True,True,'OldCount','oldcount','oldpanel'),
                                      (False,True,'NewCount','newcount','newpanel')]:
        impl=source(old).split('module Pending')[0]
        if count:
            impl=instrument(impl)
        extra+='module '+mod+' = struct\nmodule Engine = Adapton\n'+impl+'\nend\n'
        extra+=adapters.replace('Standing.',mod+'.').replace('Mixed',mod+'Mixed').replace('Direct',mod+'Direct')
        extra+=clients.replace('Mixed',mod+'Mixed').replace('Direct',mod+'Direct').replace('via_local','via_'+local).replace('via_direct','via_'+panel)
        names.extend([local,panel])
    pos=s.index('let ()=',s.index('let via_direct'))
    s=s[:pos]+extra+s[pos:]
    s=s.replace(';"local"]',';"local"'+''.join(';"'+k+'"' for k in names)+']')
    s=s.replace('| "local"->via_local()', '| "local"->via_local()'+''.join(' | "'+k+'"->via_'+k+'()' for k in names))
    s=s.replace('then via_local() else','then via_local() else'+''.join(' if args.(5)="'+k+'" then via_'+k+'() else' for k in names))
    s=s.replace('Array.make 1153 0.', 'Array.make 3201 0.')
    s=s.replace('  let line=edits.', '  if i=129 && mode="check" then start_counts:=counts ();\n  let line=edits.')
    s=s.replace('ints (Array.of_list !calls)','ints (Array.of_list (Stdlib.List.map2 (-) (counts ()) !start_counts))')
    assert 'via_newpanel()' in s and s.count('start_counts:=')==1 and '3201' in s and '!start_counts' in s
    return s

def main(case):
    n,width=occasional.cases[case]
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
                for period in periods:
                    work={}
                    for key in routes+['oldcount','oldpanel','newcount','newpanel']:
                        sig,metrics=sample((key,period),'check').split('#')
                        if ref is None:
                            ref=sig
                        assert ref==sig
                        if key=='peer' or key not in routes:
                            work[key]=list(map(int,metrics.split(',')))
                    for old,new in [('oldcount','newcount'),('oldpanel','newpanel')]:
                        x,y=work[old],work[new]
                        assert x[:2]==y[:2]==work['peer'][:2]
                        assert x[:3]==y[:3] and x[4:9]==y[4:9] and x[11]==y[11]==3072
                        assert x[5]==y[5]==work['peer'][2]==3072
                        assert x[9]==x[0] and x[10]==3072 and y[9]==y[10]==0
                        assert x[3]-y[3]==3072
                    print('OBS',json.dumps([case,runtime,seed,period,totals[period],work]),flush=True)
                for i in range(5):
                    for period in (periods if i%2==0 else periods[::-1]):
                        j=i%5
                        for k in routes[j:]+routes[:j]:
                            t=list(map(int,sample((k,period),'time').split()))
                            assert len(t)==3201 and t==sorted(t) and t[0]>0
                            print('PATH',json.dumps([case,runtime,seed,i,k,period,t[0],t[128]-t[0],t[1152]-t[128],t[-1]-t[1152]]),flush=True)
        chrome.close()

if __name__=='__main__':
    main(sys.argv[1])
