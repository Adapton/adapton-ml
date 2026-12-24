"""Fixed-shape reversal, separate timing, correctness and heap passes."""
import json
import shutil
import subprocess as sp
import browser_matched as matched

methods = ['eager','leaf','level']


def code(kind):
    s = matched.code(kind)
    key = 'if args.(5)="eager" then Eager.build reverse'
    assert s.count(key)==1
    s = s.replace(key, 'if args.(5)="leaf" then Eager.build ~memo_leaf:true reverse else '+key)
    # Counter lives in the untimed check wrapper only. The regular trial
    # receives the original reverse function.
    s = s.replace(' let edit,ask,inspect=', ''' let calls=ref 0 in
 let reverse=if mode="check" then (fun b->incr calls; reverse b) else reverse in
 let edit,ask,inspect=''')
    return s.replace('let ys=inspect()in','''if args.(5)="leaf" then (
   assert (!calls= !count+e);
   if e=0 then (
     let nodes,_=graph_size() in
     assert(nodes=6* !count-3 && (stats()).misses=2* !count-1)));
 let ys=inspect()in''')


web = """
let register name f =
 J.Unsafe.set J.Unsafe.global name (J.wrap_callback (fun _ -> f ()))
let hold x = J.Unsafe.set J.Unsafe.global "held" x
let measure input build =
 hold input;
 register "openGraph" (fun () ->
   let step,roots = build () in
   step 0;
   hold (input,roots);
   register "repairGraph" (fun () -> for e=1 to 128 do step e done))
"""
native = """
let live () =
 Gc.full_major ();
 (Gc.stat ()).live_words * (Sys.word_size/8)
let measure input build =
 let base=live () in
 let start=Gc.allocated_bytes () in
 let step,roots=build () in
 step 0;
 let a=Gc.allocated_bytes () -. start in
 let first=live () in
 for e=1 to 128 do step e done;
 let b=Gc.allocated_bytes () -. start in
 let last=live () in
 ignore(Sys.opaque_identity(input,roots,step));
 Printf.printf "%d %d %d %.0f %.0f" base first last a b
"""


def space_source(js, generator=code):
    from browser import browser, native as header
    s = generator('reverse')
    a = s.index(' let times=Array.make')
    b = s.index(' let owner=',a)
    c = s.index(' for e=0 to 128 do',b)
    d = s.index('  let p=if e=0',c)
    e = s.index('  ask();times.',d)
    return ((browser+web if js else header+native) + s[:a] +
            ' measure (raw,positions) (fun () ->\n'+s[b:c]+
            ' let step e =\n'+s[d:e]+
            '  ask() in step,(edit,ask,inspect,owner,chunks))\n'+s[s.rindex('let () ='):])


def space(methods=methods, generator=code):
    from browser import root, directory, sync_playwright
    from prefix_space import web as sample
    work = root/directory
    rules = []
    for name,mode,lib in [('webspace','js','js_of_ocaml'),('nativespace','exe','mtime.clock.os')]:
        (work/(name+'.ml')).write_text(space_source(mode=='js', generator))
        rules.append(f'(executable (name {name}) (modules {name}) (modes {mode}) (libraries adapton incremental {lib}))')
    (work/'dune').write_text('\n'.join(rules))
    sp.run(['dune','build','--profile','release',directory/'webspace.bc.js',directory/'nativespace.exe'],cwd=root,check=True)
    folder = root/'_build/default'/directory
    script = (folder/'webspace.bc.js').read_text()
    with sync_playwright() as pw:
        chrome = pw.chromium.launch(executable_path=shutil.which('google-chrome'))
        for seed in range(12345,12348):
            for m in methods:
                args = ['space','50000',str(seed),'0',m]
                data = sp.check_output([folder/'nativespace.exe',*args],text=True)
                counts = list(map(int,data.split()))
                live = [sample(chrome,script,args) for _ in range(3)]
                allocations = [sample(chrome,script,args,True) for _ in range(3)]
                assert len(counts)==5 and min(allocations)>0
                print('SPACE',json.dumps([seed,m,counts,live,allocations]))
        chrome.close()


if __name__ == '__main__':
    matched.suite.main('reverse', methods=methods, generator=code)
    matched.native(methods,code)
    space()
