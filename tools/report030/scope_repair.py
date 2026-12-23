"""Paired scope repair probes for native OCaml and js_of_ocaml."""
import json
import shutil
import subprocess as sp
import sys
from playwright.sync_api import sync_playwright
from browser import browser, native, root, directory
from scope_fixed import generate, values_many, values_one

folder = root/directory.parent
methods = ['values','tagged','projected','peer']
counts = """
let visits = ref 0 and slots = ref 0
let count body =
 if args.(1)="check" then (incr visits; slots := !slots + Array.length body)
"""
trial = """
let () =
  let enabled = ref false in assert (enabled:=true; true);
  if not !enabled then failwith "oracle disabled";
  set_mode Timing;
  Gc.full_major ();
  let times = Array.make 129 0. in
  let start = now () in
  prepare ();
  let edit,ask,inspect = match args.(5) with
    | "fresh" -> fresh ()
    | "peer" | "peer-cut" -> peer ()
    | "values" -> values ()
    | "tagged" -> tagged ()
    | "projected" | "projected-cut" -> projection ()
    | _ -> assert false in
  for i=0 to 128 do
    let line = edits.(max 0 (i-1)/2) in
    let x = if i mod 2=1 then line else -1 in
    if i>0 then edit owner.(line) x;
    ask ();
    times.(i) <- 1e6 *. (now () -. start);
    if mode="check" then (
      verify x (inspect ());
      if i=0 then (visits:=0;slots:=0))
  done;
  if mode="check" then (
    let ints a = String.concat "," (Array.to_list (Array.map string_of_int a)) in
    publish (Printf.sprintf "%d %d|" !visits !slots ^ ints (Array.map encode program)
             ^ ";" ^ ints starts ^ ";" ^ ints edits))
  else publish (String.concat " " (Array.to_list (Array.map (Printf.sprintf "%.0f") times)))
"""
one_verify = """
let verify omit outputs =
  let last = ref 0 in
  Array.iteri (fun i op ->
    let v = if i=omit then 0 else if op=0 then !last else (
      last := (if op=1 then i+1 else -(i+1)); 0) in
    let j = owner.(i) in
    assert (outputs.(j).(i-starts.(j))=v)) program
"""


def code(width, js):
    prefix = browser if js else native
    fixed = (folder/'scope_fixed.ml').read_text()
    projection = (folder/'scope_projection.ml').read_text()
    if width in (1,8):
        base = generate(width,js).split(fixed)[0]
        assert base.startswith(prefix)
        body = base[len(prefix):].replace('read (a,body,omit)=','read (a,body,omit)=\n count body;')
        assert body.count('count body;')==1
        body += '\nlet prepare () = ()\n'
        if width==1:
            body += one_verify
            step = values_one
            project = """
let projection () = projected 0 (fun before src ->
  let bound,v,result = check (fun () -> get before) (get src) in
  (if bound then v else get before),result)
"""
        else:
            step = values_many
            project = """
let projection () = projected (Array.make width 0) (fun before src ->
  let old = get before in
  let mask,v,result = check (Array.get old) (get src) in
  for i=0 to width-1 do
    if not (has mask i) then v.(i) <- old.(i)
  done;
  v,result)
"""
    else:
        body = (folder/'scope_vocabulary.ml').read_text()
        step = """
let values () = fixed initial (fun before _ (src,dst) ->
    let old = get before in
    let v,result = check old (get src) in
    put dst result;
    v)
"""
        project = 'let projection () = projected initial compute\n'
    # Same output cell and graph. Put the omitted slot before the answer
    # so a direct edit fails structural comparison before array contents.
    tagged = fixed.replace('let fixed ', 'let tagged_graph ').replace(
        'Option.get (peek c)', 'snd (Option.get (peek c))')
    tagged += step.replace('values ()','tagged ()').replace('fixed ','tagged_graph ').replace(
        '(get src)', 'input').replace(' (src,dst) ->',' (src,dst) ->\n    let ((_,_,x) as input) = get src in').replace(
        'put dst result;', 'put dst (x,result);')
    if width != 1:
        tagged = tagged.replace("let ((_,_,x) as input) = get src in\n    let old = get before in",
                                "let old = get before in\n    let ((_,_,x) as input) = get src in")
    encode = 'let encode x = x' if width==1 else 'let encode (key,op) = key*3+op'
    return '\n'.join([prefix,counts,body,fixed,step,tagged,projection,project,encode,trial])


def main(width):
    assert width in (1,8,64,512)
    work = root/directory
    work.mkdir(exist_ok=True)
    rules = []
    for name,mode,lib in [('webprobe','js','js_of_ocaml'),('nativeprobe','exe','mtime.clock.os')]:
        (work/(name+'.ml')).write_text(code(width,mode=='js'))
        rules.append(f'(executable (name {name}) (modules {name}) (modes {mode}) (libraries adapton incremental {lib}))')
    (work/'dune').write_text('\n'.join(rules))
    sp.run(['dune','build','--profile','release',directory/'webprobe.bc.js',directory/'nativeprobe.exe'],cwd=root,check=True)
    build = root/'_build/default'/directory
    script = (build/'webprobe.bc.js').read_text()
    with sync_playwright() as pw:
        chrome = pw.chromium.launch(executable_path=shutil.which('google-chrome'))
        print('Chrome',chrome.version)
        def run(env,m,mode):
            args = [mode,'50000','9',str(seed),m,str(width),kind]
            if env=='native':
                return sp.check_output([build/'nativeprobe.exe',*args],text=True).strip()
            page = chrome.new_page()
            try:
                page.on('pageerror',lambda e: print('ERROR',e))
                page.evaluate('s=>{globalThis.benchArgs=s}',' '.join(['scope']+args))
                page.add_script_tag(content=script)
                value = page.evaluate('globalThis.benchResult')
                assert value
                return value
            finally:
                page.close()
        for kind in (['omit'] if width<64 else ['omit','rename']):
            clients = methods + (['projected-cut','peer-cut'] if kind=='rename' else [])
            for seed in (17,42,73):
                ref = run('native','fresh','check').split('|')[1]
                for m in clients:
                    a = run('native',m,'check')
                    assert a==run('chrome',m,'check') and a.split('|')[1]==ref
                    print('WORK',width,kind,seed,m,a.split('|')[0],ref.split(';')[-1][:22])
                for rep in range(len(clients)):
                    for env in (['chrome','native'] if (rep+seed)%2 else ['native','chrome']):
                        for m in clients[rep:]+clients[:rep]:
                            v = list(map(int,run(env,m,'time').split()))
                            assert len(v)==129 and v[0]>0 and v==sorted(v)
                            print('TRACE',json.dumps([width,kind,seed,rep,env,m,v],separators=(',',':')))
        chrome.close()


if __name__=='__main__':
    main(int(sys.argv[1]))
