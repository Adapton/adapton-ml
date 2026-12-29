from pathlib import Path
here=Path(__file__).resolve().parent
base=here.parent/'tools/standing/editor89'
modules=[]
def profile(s):
    i=s.index('let check read')
    s=s[:i]+"""
let scans = ref 0 and slots = ref 0 and extra = ref 0 and envs = ref 0
let overrides = ref 0 and leaves_run = ref 0 and joins = ref 0
let scan_time = ref 0. and repair_time = ref 0. and panel_time = ref 0.
let current = ref (-1)
let original_check read"""+s[i+len('let check read'):]
    i=s.index('let name s a=')
    s=s[:i]+"""
let check read ((a,body,_) as input) =
  incr scans;
  slots := !slots + Array.length body;
  if a <> !current then extra := !extra + Array.length body;
  let start = now () in
  let result = original_check read input in
  scan_time := !scan_time +. (now () -. start);
  result
let export v x = incr envs; if v <> x then incr overrides; x
"""+s[i:]
    s=s.replace('if has mask i then u.(i) else v)) env;', 'export v (if has mask i then u.(i) else v))) env;')
    s=s.replace('if bound then v else old);','export old (if bound then v else old));')
    s=s.replace('fun (_,_,r) -> Leaf r','fun (_,_,r) -> incr leaves_run; Leaf r')
    s=s.replace('fun l r -> Pair(l,r)','fun l r -> incr joins; Pair(l,r)')
    s=s.replace('  if i>0 then edit owner.(line) omit;', '''  current := starts.(owner.(line));
  let t0 = now () in
  if i>0 then edit owner.(line) omit;''')
    s=s.replace('  ask();\n  if period','  ask();\n  let t1 = now () in\n  if period')
    s=s.replace('  if mode="check" then (calls:=','''  let t2 = now () in
  if i=0 then (
    Stdlib.List.iter (fun x -> x := 0) [scans;slots;extra;envs;overrides;leaves_run;joins];
    scan_time:=0.)
  else (
    repair_time := !repair_time +. (t1 -. t0);
    panel_time := !panel_time +. (t2 -. t1));
  if mode="check" then (calls:=''')
    return s+"""
let () = Printf.eprintf "%d %d %d %d %d %d %d %.9f %.9f %.9f\\n"
  !scans !slots !extra !envs !overrides !leaves_run !joins !scan_time !repair_time !panel_time
"""
def fast(s):
    start=s.index(' let result=Array.mapi(fun j ')
    end=s.index(')body in',start)+len(')body in')
    one='single' in name
    code=s[start:end].split('->',1)[1].split(')body in')[0]
    return s[:start]+""" let len=Array.length body in
 let result=Array.make len 0 in
 for j=0 to len-1 do
   let """+('op' if one else '(key,op)')+"""=body.(j) in
   result.(j) <- ("""+code+""")
 done;"""+s[end:]
for name in ['scope','single']:
    s=(base/('native'+name+'.ml')).read_text()
    for kind,src in [('base',s),('fast',fast(s)),('diag',profile(s))]:
        modules.append(kind+name)
        (here/(kind+name+'.ml')).write_text(src)
(here/'dune').write_text('(executables (names '+' '.join(modules)+') (libraries adapton incremental mtime.clock.os))\n')
s=(here/'fastscope.ml').read_text()
i=s.index('(* Adapter for Report 026')
s=s[:i]+"""let () =
 if args.(9)<>"original" then (
  let frozen=Array.of_list (Stdlib.List.map int_of_string (String.split_on_char ',' args.(9))) in
  assert (Array.length frozen=Array.length edits);
  Array.blit frozen 0 edits 0 (Array.length edits))
"""+s[i:]
(here/'sweep.ml').write_text(s)
p=here/'dune'
p.write_text(p.read_text().replace('(names ', '(names sweep '))
(here/'deep.ml').write_text(s.replace('I.State.t 8192','I.State.t 16384'))
p.write_text(p.read_text().replace('(names sweep ', '(names deep sweep '))
