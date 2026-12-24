from pathlib import Path
import sys, subprocess as sp, os, json
base=Path(sys.argv[1]).resolve()
jobs={'sort10':'demand S 10 adapton M','sort100':'demand S 100 adapton M',
      'general':'scope M 50000 9 S general 8','bespoke':'scope M 50000 9 S bespoke 8',
      'disk':'hull S 10000 disk 7 isolate M pivot ordinary pivot',
      'gaussian':'hull S 10000 gaussian 7 isolate M pivot ordinary pivot',
      'quad':'quad S 100000 uniform adapton M','matrix':'matrix S 128 A adapton M',
      'reverse':'reversal M 50000 S 0 adapton'}
for job in sys.argv[2:] or jobs:
    for seed in ([17,42,73] if job in ('general','bespoke') else [12345,12346,12347]):
        for i in range(-2,6):
            variants=['stock',os.getenv('VARIANT032','combined')]
            if (seed+i)%2: variants.reverse()
            for v in variants:
                exe,*args=jobs[job].replace('S',str(seed)).replace('M','check' if i==-2 else 'time').split()
                result=sp.check_output([base/v/exe,*args],env=dict(os.environ,SPACE032=str(int(i==-1))),text=True)
                if i==-2: continue
                if i==-1: row=list(map(int,result.split('SPACE ')[1].split()))
                else:
                    row=list(map(int,result.split(',')[7:] if exe=='reversal' else result.split()))
                    if exe not in ('scope','reversal'): row=[round(x/1000) for x in row]
                    assert len(row)==(33 if exe in ('matrix','hull') else 129) and sorted(row)==row
                print(json.dumps([job,seed,i,v,row]),flush=True)
