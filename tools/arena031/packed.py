"""Generate typed flat trace records for the disposable matrix build."""
import re

# No Obj indexing or casts. Every group of fields is inside its owner record.
fields = dict(id=('int','0'), source=('slot','nowhere'), target=('slot','nowhere'),
              action=('action','Forcing []'), seen=('value','empty_seen'),
              hist=('hist','no_hist'), signaled=('bool','false'), live=('bool','false'))

def storage():
    yield 'type packed_trace = Vacant'
    for w in (2,4):
        yield f'  | Width{w} of {{'
        for i in range(w):
            for k,(ty,_) in fields.items():
                yield f'      mutable e{i}_{k} : {ty};'
        yield '    }'
    yield 'let allocate_width = function'
    for w in (2,4):
        yield f'  | {w} -> Width{w} {{'
        for i in range(w):
            for k,(_,v) in fields.items():
                yield f'      e{i}_{k} = {v};'
        yield '    }'
    yield '''  | _ -> invalid_arg "trace width"
let owners = ref [|Vacant|]
let next_owner = ref 1
let start_region count =
  owners := Array.make (count+1) Vacant;
  next_owner := 1
let allocate_trace width =
  let n = !next_owner in
  if n >= Array.length !owners then begin
    if not !e.history_on then failwith "fixed region exhausted";
    let more = Array.make (2*n) Vacant in
    Array.blit !owners 0 more 0 n;
    owners := more
  end;
  !owners.(n) <- allocate_width width;
  incr next_owner;
  n
let trace_width n =
  match !owners.(n) with Vacant -> 0 | Width2 _ -> 2 | Width4 _ -> 4
let position n i = (n lsl 2) lor i
let each_edge f n =
  for i=0 to trace_width n - 1 do f (position n i) done
let detached = 0'''
    for k,(ty,v) in fields.items():
        for setter in (False,True):
            yield f'let {"write" if setter else "read"}_{k} (p:int) '+(f'(v:{ty})' if setter else f': {ty}')+' ='
            yield '  match !owners.(p lsr 2) with'
            yield '  | Vacant -> '+('invalid_arg "detached write"' if setter else v)
            for w in (2,4):
                yield f'  | Width{w} r -> (match p land 3 with'
                for i in range(w):
                    yield f'      | {i} -> r.e{i}_{k}'+(' <- v' if setter else '')
                yield '      | _ -> invalid_arg "edge offset")'

def pack(t,blocks,change):
    m=t/blocks/'matrix.ml'
    change(m,'let staged_product direct =','''let staged_product direct =
  start_region (2*m*m-1);''')
    change(m,' run clock 32 edit ask (fun _->verify);',''' run clock 32 edit ask (fun _->verify);
 if not (history_mode ()) then assert (!next_owner = 2*m*m);''')
    p=t/'src/engine.ml'
    s=p.read_text()
    def cut(a,b,repl):
        nonlocal s
        i=s.index(a)
        s=s[:i]+repl+'\n'+s[s.index(b,i):]
    cut('type edge = {','and action =','type edge = int')
    s=s.replace('mutable trace : edge array;', 'mutable trace : int;').replace('mutable old : edge array;', 'mutable old : int;')
    cut('let detached =','let trace_len =','\n'.join(storage()))
    cut('let trace_push ','let reserve_trace ','let clear_trace _ = ()')
    cut('let reusable (','(* (performance mode) The top level','')
    cut('(* a copy of the graph','(** The graph\'s size','let scratch (_ : unit -> \'a) : \'a = failwith "single fixed graph only"')
    s=s.replace('trace_buf := [||];','start_region 0;')
    s=s.replace('Array.length f.old','trace_width f.old').replace('Array.make width detached','allocate_trace width')
    s=s.replace('Array.length trace','trace_width trace').replace('trace.(i)','(position trace i)')
    s=s.replace('Array.iter remove_edge','each_edge remove_edge').replace('Array.iter pend','each_edge pend')
    s=s.replace('let unpend (old : edge array) =\n  Array.iter','let unpend (old : int) =\n  each_edge')
    s=s.replace('Array.to_list (Array.map (fun (x : edge) -> x.id) t.trace)',
                'Stdlib.List.init (trace_width t.trace) (fun i -> read_id (position t.trace i))')
    s=re.sub(r'trace(\s*(?:=|<-)\s*)\[\|\|\]',r'trace\g<1>0',s)
    s=s.replace('Array.iter remove_edge t.trace;', 'each_edge remove_edge t.trace;')
    s=s.replace('each_edge remove_edge t.trace;\n      [||]','each_edge remove_edge t.trace;\n      0')
    s=s.replace('let x = f.old.(i) in\n      if x == detached then','let x = position f.old i in\n      if read_id x = 0 then')
    cut('  let x =\n    {\n      id;\n      source;', '  !g.edges <- !g.edges + 1;', '''  let x = match en.stack with
    | f :: _ ->
        if f.opos >= trace_width f.old then failwith "layout overflow";
        let p = position f.old f.opos in
        f.opos <- f.opos + 1;
        p
    | [] ->
        if not en.history_on then failwith "unexpected outer edge";
        position (allocate_trace 2) 0 in
  write_id x id;
  write_source x source;
  write_target x target;
  write_action x action;
  write_seen x seen;
  write_hist x (if en.history_on then {
    source_meta = (match en.stack with f :: _ -> f.version | [] -> 0);
    target_meta;
    meta_times = ((match meta_begin with Some m -> m | None -> en.meta), en.meta)
  } else no_hist);
  write_signaled x false;
  write_live x true;''')
    s=s.replace('match x with\n          | { action = Put a; source = src; hist = { source_meta; _ }; _ }',
                'let src = read_source x and source_meta = (read_hist x).source_meta in\n          match read_action x with\n          | Put a')
    s=s.replace('demand.action <- Forced p','write_action demand (Forced p)')
    s=s.replace('demand.seen <- (match','write_seen demand (match')
    s=re.sub(r'\b(x|demand)\.(live|action|signaled|hist|seen) <- (\w+)',r'write_\2 \1 \3',s)
    # Checkpoint inspects History.edge records, which have their own fields.
    s=re.sub(r'\b(x|edge|demand|a\.\(i\))\.('+'|'.join(fields)+r')\b(?!\.space)',r'(read_\2 \1)',s)
    p.write_text(s)
