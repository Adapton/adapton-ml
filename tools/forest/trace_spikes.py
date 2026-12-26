"""Separate diagnostic sessions. Do not use marked runs for crossover ratings."""
import gzip
import json
import shutil
from pathlib import Path
from playwright.sync_api import sync_playwright
from run import build


def trace(chrome, script, client, seed, rep, steps=120):
    page = chrome.new_page()
    try:
        cdp = page.context.new_cdp_session(page)
        events, done, errors = [], [], []
        page.on('pageerror', lambda e: errors.append(str(e)))
        cdp.on('Tracing.dataCollected', lambda x: events.extend(x['value']))
        cdp.on('Tracing.tracingComplete', lambda x: done.append(x))
        args = f'forest time {client} 1000000 0 {seed} {steps} root 3'
        page.evaluate("""args => {
          globalThis.benchArgs=args
          let i=-1
          globalThis.tickForest=()=>performance.mark('forest-step-'+i++).startTime
        }""", args)
        cdp.send('Tracing.start', {
            'categories': 'blink.user_timing,devtools.timeline,v8,v8.execute,disabled-by-default-v8.gc,disabled-by-default-v8.compile',
            'transferMode': 'ReportEvents'})
        page.add_script_tag(content=script)
        cdp.send('Tracing.end')
        for _ in range(400):
            if done:
                break
            page.wait_for_timeout(25)
        assert done and not done[0].get('dataLossOccurred') and not errors, (done, errors)
        marks = {int(e['name'][12:]): e for e in events
                 if e.get('name','').startswith('forest-step-') and e['ph'] in ('R','I','i')}
        if len(marks) != steps+2:
            print('MARKS', len(marks), [e for e in events if 'forest-step-' in e.get('name','')][:2])
        assert set(marks)==set(range(-1,steps+1)),len(marks)
        tid = marks[0]['tid']
        start, end = marks[-1]['ts'], marks[steps]['ts']
        spans = [e for e in events if e['ph']=='X' and e.get('dur',0)>0
                 and e['ts']<end and e['ts']+e['dur']>start]
        main = [e for e in spans if e['tid']==tid and e['ts']>=start]
        def interval(i):
            a,b = marks[i-1]['ts'],marks[i]['ts']
            hits = sorted(((min(b,e['ts']+e['dur'])-max(a,e['ts']),e['name'])
                           for e in main if e['ts']<b and e['ts']+e['dur']>a),reverse=True)
            return [b-a,i,hits[:8]]
        times = [interval(i) for i in range(steps+1)]
        peak = max(times[1:])
        print('PEAK',json.dumps([client,seed,rep,steps,peak]))
        # Preserve spans, including worker threads, for checking overlaps.
        data = dict(client=client,seed=seed,rep=rep,steps=steps,tid=tid,
                    intervals=times,marks=[marks[i]['ts'] for i in range(-1,steps+1)],
                    spans=[[e['ts'],e['dur'],e['tid'],e['name']] for e in spans])
        with gzip.open(f'forest-trace-{client}-{seed}-{rep}-{steps}.json.gz','wt') as f:
            json.dump(data,f)
    finally:
        page.close()


if __name__=='__main__':
    _, path = build(markers=True)
    script = Path(path).read_text()
    with sync_playwright() as pw:
        chrome = pw.chromium.launch(executable_path=shutil.which('google-chrome'))
        for rep in range(3):
            for seed in [17,42,73]:
                for m in ['indexed','compact','overlay']:
                    trace(chrome,script,m,seed,rep)
        # Move the undo boundary from 60 to 120 and change the input history.
        for m in ['indexed','compact','overlay']:
            trace(chrome,script,m,42,0,240)
        chrome.close()
