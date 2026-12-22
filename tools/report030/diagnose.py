"""Validate each plan and variant. Keep counts separate from elapsed times."""
import json,os,subprocess,tempfile
from pathlib import Path
from plans import cases

root=Path('_build/default/tools/report030')
with tempfile.TemporaryDirectory() as tmp:
 for name,plan,expected in cases():
    file=Path(tmp)/name
    plan.write(file)
    def run(exe,m,mode,big=False):
        env=dict(os.environ)
        if big: env['OCAMLRUNPARAM']='s=4M'
        return list(map(json.loads,subprocess.check_output([root/(exe+'.exe'),m,file,mode],env=env,text=True).splitlines()))
    for m in ['adapton','incremental','direct']:
        assert run('probe',m,'check')==expected
        counts=run('probe',m,'count')
        print('COUNTS30',name,m,json.dumps(counts),flush=True)
    variants=[('trial',m,big) for big in (False,True) for m in ('adapton','incremental')]
    variants += [('probe',m,True) for m in ('adapton','direct')]
    for v in variants:
        exe,m,big=v
        assert run(exe,m,'check',big)==expected
    for r in range(24):
        for exe,m,big in variants:
            times=run(exe,m,'time',big)
            print('TIMES30',name,exe,m,int(big),r,json.dumps(times),flush=True)
        variants=variants[1:]+variants[:1]
