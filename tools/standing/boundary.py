"""Separate the ordinary force chain from the observer and shared panel work."""
import sys
import occasional

routes = ['peer','standing','export','direct','local']
base = occasional.generate

def generate(case):
    code = base(case)
    a = code.index('let standing () =')
    b = code.index('let ()=',a)
    start = code.index('module Mixed () = struct')
    end = code.index('let period =',start)
    adapter = code[start:end].replace('module Mixed','module Direct').replace(
        'Standing.observe_export group ~name:(Symbol.text "result") t',
        'Standing.observe_reader group t')
    extra = ''
    for route in routes[2:]:
        body = code[a:b].replace('let standing () =','let via_'+route+' () =')
        if route=='direct':
            body = body.replace('Mixed ()','Direct ()').replace('force (fst root)','(fst root) ()')
        else:
            x = body.index('  let ordinary_panel')
            y = body.index('  edit,ask,inspect',x)
            read = '(fun () -> force (fst root))' if route=='export' else '!editor'
            body = body[:x]+'  panel := '+read+';\n'+body[y:]
        extra += body
    code = code[:b]+adapter+extra+code[b:]
    code = code.replace(';"standing"]',';"standing";"export";"direct";"local"]')
    code = code.replace('| "standing"->standing()', '| "standing"->standing() | "export"->via_export() | "direct"->via_direct() | "local"->via_local()')
    code = code.replace('then standing() else','then standing() else if args.(5)="export" then via_export() else if args.(5)="direct" then via_direct() else if args.(5)="local" then via_local() else')
    assert code.count('editor :=')==5 and 'direct()' in code and 'observe_reader' in code
    return code

if __name__=='__main__':
    occasional.generate = generate
    occasional.clients = [(engine,str(period)) for period in (9,33) for engine in routes]
    occasional.main(sys.argv[1])
