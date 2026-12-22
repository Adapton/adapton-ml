"""Generate one width/position dispatch per operation, keeping packed storage."""
from pathlib import Path
import re, sys, tempfile
sys.path.insert(0,str(Path(__file__).resolve().parents[1]/'arena031'))
from replay import main

def fields(body,var,i):
    """Within an arm the inline record r is in scope and position i is constant."""
    body=re.sub(r'\bread_(\w+) '+var+r'\b',rf'r.e{i}_\1',body)
    body=re.sub(r'\bwrite_(\w+) '+var+r' ',rf'r.e{i}_\1 <- ',body)
    assert not re.search(r'\b(read|write)_\w+ ',body), body
    return body

def dispatch(body,var,vacant='invalid_arg "missing trace"'):
    arms=[f'(match !owners.({var} lsr 2) with',f'| Vacant -> {vacant}']
    for w in (2,4):
        arms.append(f'| Width{w} r -> (match {var} land 3 with')
        for i in range(w):
            arms.append(f'| {i} -> (\n{fields(body,var,i)}\n)')
        arms.append('| _ -> invalid_arg "edge offset")')
    return '\n'.join(arms)+')'

def whole(body,join,empty):
    arms=['(match !owners.(trace) with',f'| Vacant -> {empty}']
    for w in (2,4):
        seq=join.join('('+fields(body,'x',i)+')' for i in range(w))
        arms.append(f'| Width{w} r -> ({seq})')
    return '\n'.join(arms)+')'

def generate(path):
    s=path.read_text()
    def splice(start,end,transform):
        nonlocal s
        assert s.count(start)==1,start
        i=s.index(start)
        j=s.index(end,i)
        s=s[:i]+transform(s[i:j])+s[j:]
    def op(start,end,var,empty=None):
        splice(start,end,lambda body: dispatch(body,var,*([empty] if empty else [])))

    # Keep the history and counting side effects from the same source.
    mark=s.split('let set_signaled (x : edge) b =\n')[1].split('\n\n')[0]
    def with_mark(body,flag):
        expr=re.sub(r'\bx\b','edge',mark)
        expr=re.sub(r'\bb\b',flag,expr)
        old='set_signaled edge '+flag
        assert body.count(old)==1
        return dispatch(body.replace(old,'('+expr+')'),'edge')

    splice('          if (read_live edge) then begin','\n        done',
           lambda body: with_mark(body,'true'))
    splice('    if not (read_live edge) then false','\nand repair (',
           lambda body: with_mark(body,'false'))
    op('  if (read_live x) then begin\n    if !counting','\n\n(* Signaling','x','()')
    op('      if read_id x = 0 then','\n  | _ -> fresh_edge','x')
    op('  write_id x id;', ';\n  !g.edges <- !g.edges + 1;', 'x')
    op('      if (read_live demand) then begin',';\n      if any_signaled trace','demand','()')

    # These operations visit a whole trace. Select width once, then emit
    # fields in original trace order. Preserve short-circuiting for dirtiness.
    def emit_pend(body):
        return 'let pend_trace trace =\n'+whole(body.split('=\n',1)[1],';\n','()')
    splice('let pend (x : edge) =','\n\n(* the edges still pending',emit_pend)
    assert s.count('each_edge pend t.trace')==1
    s=s.replace('each_edge pend t.trace','pend_trace t.trace')
    splice('let edge_signaled (x : edge)', '\n\n(* whether the thunk',
           lambda _: 'let any_signaled trace =\n'+whole(
               '(read_live x) && (read_signaled x)',' || ','false'))
    path.write_text(s)

if __name__=='__main__':
    assert sys.argv[1] in ('A','B')
    with tempfile.TemporaryDirectory() as tmp: main(Path(tmp),sys.argv[1],generate)
