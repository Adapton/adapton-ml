"""Full demand guard for Report 030. Same input, merges and demands as native."""
from browser import browser, native, root, directory, sp, shutil, sync_playwright, json

# js_of_ocaml ints cannot hold x * 100000 + slot. Keep both fields in
# verification. At full demand every value passes the peer's rank filter.
# Produce exactly the original wrapped 32-bit sequence before starting time.
generator = """
module Portable = struct
 let next x =
   let wide = Int64.mul (Int64.of_int x) 48271L in
   Int64.to_int (Int64.rem (Int64.logand wide 0xffffffffL) 0x7fffffffL)
 let generate_random_input seed n =
   let x = ref seed in
   Array.init n (fun i -> x := next !x; i+1, !x mod (137*n))
end
"""
trial = """
let checking = args.(4)="check"
let () = assert (fraction=100); set_mode Timing
let gold = Array.map snd raw
let () = Gc.full_major()
let start = now()
let trial edit ask inspect =
 let times = Array.make 129 0. in
 for i=0 to 128 do
   if i>0 then (let p,x=edits.(i-1) in edit p x);
   let answer=Sys.opaque_identity(ask()) in
   times.(i) <- 1e6 *. (now() -. start);
   if checking then (
     if i>0 then (let p,x=edits.(i-1) in gold.(p)<-x);
     let actual = inspect answer in
     (* Strict key/slot ordering gives uniqueness. Size n plus in-range
        matching slots therefore proves a complete stable permutation. *)
     if Array.length actual <> n then failwith "wrong length";
     Array.iteri (fun j ((x,p) as entry) ->
       if x<>gold.(p) || (j>0 && actual.(j-1)>=entry)
       then failwith (Printf.sprintf "wrong item at edit %d position %d" i j)) actual)
 done;
 if checking then (
   let b=Buffer.create 1000000 in
   Array.iter (fun (s,x)-> Printf.bprintf b "%d,%d;" x (Symbol.whole_level s)) raw;
   Array.iter (fun (p,x)-> Printf.bprintf b "%d,%d;" p x) edits;
   publish (Buffer.contents b))
 else publish (String.concat " " (Array.to_list (Array.map (Printf.sprintf "%.0f") times)))
"""


def source():
    src = root/'tools/report030/demand'
    sorts = (src/'sorts.ml').read_text()
    driver = (src/'demand.ml').read_text()
    driver = driver[:driver.index('let packed=')] + trial + driver[driver.index('let unpack tree='):]
    driver = driver[:driver.index(' let stop () =')] + driver[driver.index(' if not peer then ('):]
    driver = driver[:driver.index('  let take a=')] + '  let take a=Some a in\n' + driver[driver.index('  let main=build'):]
    replacements = [
        ('|_->thunk name Filter.sort (stop(),tree)', '|_->assert false'),
        ('let cutoff=if fraction=0 then max_int else if fraction=100 then max_int else stop()', 'let cutoff=max_int'),
        ('if x*n+Filter.slot s<fst bound then ', ''),
        ('v*n+Filter.slot s', 'v,Filter.slot s'),
        ('x*n+Filter.slot s', 'x,Filter.slot s'),
        ('|"fresh"->fresh()', ''),
    ]
    for a,b in replacements:
        assert driver.count(a)==1, a
        driver = driver.replace(a,b)
    driver = driver.replace('Random.', 'Portable.')
    return (generator+'\nmodule Sorts = struct\n'+sorts+'\nend\n'+driver).replace('Sys.argv','args')


def main(source=source, demand="100", variants=None, counter='MERGED'):
    work = root/directory
    work.mkdir(exist_ok=True)
    rules = []
    for name,prefix,mode,libs in [('websort',browser,'js','js_of_ocaml'),('nativesort',native,'exe','mtime.clock.os')]:
        (work/(name+'.ml')).write_text(prefix+source())
        rules.append(f'(executable (name {name}) (modules {name}) (modes {mode}) (libraries adapton incremental {libs}))')
    (work/'dune').write_text('\n'.join(rules))
    sp.run(['dune','build','--profile','release',directory/'websort.bc.js',directory/'nativesort.exe'],cwd=root,check=True)
    folder = root/'_build/default'/directory
    script = (folder/'websort.bc.js').read_text()
    with sync_playwright() as pw:
        chrome = pw.chromium.launch(executable_path=shutil.which('google-chrome'))
        print('Chrome',chrome.version)
        def run(env, method, mode):
            args = [str(seed), demand, method, mode]
            if env=='native':
                return sp.check_output([folder/'nativesort.exe',*args],text=True).strip()
            page = chrome.new_page()
            try:
                page.on('pageerror', lambda err: print('ERROR',err))
                page.evaluate('s=>{globalThis.benchArgs=s}', ' '.join(['sort']+args))
                page.add_script_tag(content=script)
                result = page.evaluate('globalThis.benchResult')
                assert result
                return result
            finally:
                page.close()
        methods = variants or ['adapton','incremental','structural']
        for seed in range(12345,12348):
            def check(env, method):
                raw = run(env,method,'check')
                if variants is None:
                    return raw
                counts, program = raw.split('|',1)
                print(counter,seed,env,method,counts)
                return program
            reference = check('native','adapton')
            for env in ('chrome','native'):
                for method in methods:
                    assert check(env,method)==reference
                print('CHECKSORT',seed,env,reference.split(';')[-129:-127])
            for rep in range(len(methods)):
                for env in (['chrome','native'] if (rep+seed)%2 else ['native','chrome']):
                    for method in methods[rep:]+methods[:rep]:
                        xs = list(map(int,run(env,method,'time').split()))
                        assert len(xs)==129 and 0<xs[0] and xs==sorted(xs)
                        print('SORTWEB',json.dumps([seed,rep,env,method,xs],separators=(',',':')))
        chrome.close()


if __name__=='__main__':
    main()
