"""Specialize the fixed-width trace operations that remain in Separate."""
from pathlib import Path
import re, sys, tempfile
sys.path.insert(0,str(Path(__file__).resolve().parents[1]/'direct031'))
from direct import main, generate as packed_operations

def unroll(body,join,empty):
    arms=['match Array.length trace with',f'| 0 -> {empty}']
    for width in (2,4):
        steps=[f'(let x = trace.({i}) in {body})' for i in range(width)]
        arms.append(f'| {width} -> '+join.join(steps))
    return '\n'.join(arms+['| _ -> invalid_arg "unexpected trace width"'])

def generate(path):
    s=path.read_text()
    def replace(start,end,emit):
        nonlocal s
        assert s.count(start)==1,start
        i=s.index(start)
        j=s.index(end,i)
        s=s[:i]+emit(s[i:j])+s[j:]

    # Direct edge references already give unmediated access to the fields.
    # As in the packed generator, fuse marking with the signal and repair paths.
    mark=s.split('let set_signaled (x : edge) b =\n')[1].split('\n\n')[0]
    for flag in ('true','false'):
        call='set_signaled edge '+flag
        assert s.count(call)==1
        expr=re.sub(r'\bx\b','edge',mark)
        s=s.replace(call,'('+re.sub(r'\bb\b',flag,expr)+')')

    def pending(src):
        body=src.split('=\n',1)[1]
        return 'let pend_trace (trace : edge array) =\n'+unroll(body,';\n','()')
    replace('let pend (x : edge) =','\n\n(* the edges still pending',pending)
    assert s.count('Array.iter pend t.trace')==1
    s=s.replace('Array.iter pend t.trace','pend_trace t.trace')
    def dirty(src):
        test=src.split(' = ',1)[1].splitlines()[0]
        assert test=='x.live && x.signaled'
        return 'let any_signaled (trace : edge array) =\n'+unroll(test,' ||\n','false')
    replace('let edge_signaled (x : edge)', '\n\n(* whether the thunk',dirty)
    path.write_text(s)

if __name__=='__main__':
    assert sys.argv[1] in ('A','B')
    with tempfile.TemporaryDirectory() as tmp:
        main(Path(tmp),sys.argv[1],packed_operations,generate)
