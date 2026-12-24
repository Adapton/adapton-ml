"""Build disposable fixed scope engines with trace-local edge storage."""
import re
from scope_links import main, sub, variant as links

methods = ['fixed','boxed','inline','masks','peer','typedpeer']
fields = dict(id=('int','0'), target=('slot','nowhere'), action=('action','Forcing []'),
              hist=('hist','no_hist'), live=('bool','false'), signaled=('bool','false'))


def layout(method):
    # Up to two child demands, two reads and one write. Reserve five
    # positions for every trace, including leaves. Owner zero is detached.
    masks = method == 'masks'
    boxed = method == 'boxed'
    keys = [k for k in fields if not masks or k not in ('live','signaled')]
    def decl(prefix):
        return ' '.join(f'mutable {prefix}{k}: {fields[k][0]};' for k in keys)
    def init(prefix):
        return ' '.join(f'{prefix}{k} = {fields[k][1]};' for k in keys)
    if boxed:
        yield 'type box = { '+decl('b_')+' }'
        yield 'let box () = { '+init('b_')+' }'
    yield 'type owner = { src: slot; mutable width: int;'
    if masks:
        yield 'mutable live_bits:int; mutable signaled_bits:int;'
    for i in range(5):
        yield f'p{i}: box;' if boxed else decl(f'p{i}_')
    yield '}'
    yield 'let make_owner src = {src; width=0;'
    if masks:
        yield 'live_bits=0; signaled_bits=0;'
    for i in range(5):
        yield f'p{i}=box ();' if boxed else init(f'p{i}_')
    yield '''}
let detached = 0
let dummy = make_owner nowhere
let owners = ref [|dummy|]
let used = ref 0
let reserve n = owners:=Array.make (n+1) dummy; used:=0
let begin_trace old src =
  if old<>0 then old else (
    incr used;
    !owners.(!used)<-make_owner src;
    !used)
let width n = !owners.(n).width
let position n i = (n lsl 3) lor i
let each f n = for i=0 to width n-1 do f (position n i) done
let finish_trace f =
  if f.opos<3 || f.opos>5 then failwith "unexpected scope width";
  !owners.(f.fstart).width<-f.opos; f.fstart
let read_source x = !owners.(x lsr 3).src'''
    for k in fields:
        for write in (False, True):
            yield ('let write_'+k+' x v =' if write else 'let read_'+k+' x =')
            yield '  let r = !owners.(x lsr 3) in'
            if k not in keys:
                yield '  let bit = 1 lsl (x land 7) in'
                if write:
                    yield f'  r.{k}_bits <- (if v then r.{k}_bits lor bit else r.{k}_bits land (lnot bit))'
                else:
                    yield f'  r.{k}_bits land bit <> 0'
            else:
                yield '  match x land 7 with'
                for i in range(5):
                    access = f'r.p{i}.b_{k}' if boxed else f'r.p{i}_{k}'
                    yield f'  | {i} -> '+access+(' <- v' if write else '')
                yield '  | _ -> invalid_arg "scope position"'


def variant(method):
    if method not in ('boxed','inline','masks'):
        return links(method)
    s = links('fixed')
    def cut(a,b,repl):
        nonlocal s
        i = s.index(a)
        s = s[:i]+repl+'\n'+s[s.index(b,i):]
    cut('type edge = {','and action =','type edge = int')
    cut('let detached =','let signal_buf', '\n'.join(layout(method)))
    cut('let trace_push ', 'let node_find ', '')
    cut('let reusable ', '(* (performance mode) The top level', '')
    cut('(* a copy of the graph', "(** The graph's size", '')
    cut('let check_double_use ', '(* Put [node]', 'let check_double_use _ _ = fail "history unsupported"')
    cut('and fresh_edge ?', '(* the same contents:', '''and fresh_edge ?meta_begin:_ (target : slot) _ action =
  let f = match !e.stack with f::_ -> f | [] -> fail "top edge" in
  if f.opos>=5 then fail "trace capacity";
  let x = position f.fstart f.opos in
  f.opos <- f.opos+1;
  write_id x !e.next_edge;
  !e.next_edge <- !e.next_edge+1;
  write_target x target;
  write_action x action;
  write_live x true;
  !g.edges <- !g.edges+1;
  readers_add target x;
  x''')
    s = sub(s,'trace_buf := [||];\n  trace_len := 0','reserve 0')
    s = sub(s,'let projected input =','let projected input =\n  reserve m;')
    s = sub(s,'fstart = !trace_len','fstart = begin_trace old s')
    s = sub(s,'          clear_trace f.fstart;','')
    s = sub(s,' && !trace_len = f.fstart','')
    s = sub(s,'Array.to_list (Array.map (fun (x : edge) -> x.id) t.trace)',
            'Stdlib.List.init (width t.trace) (fun i -> read_id (position t.trace i))')
    s = s.replace('trace : edge array;', 'trace : int;').replace('old : edge array;', 'old : int;')
    s = sub(s,'let unpend (old : edge array) =\n  Array.iter','let unpend (old : int) =\n  each')
    s = s.replace('Array.iter remove_edge','each remove_edge').replace('Array.iter pend','each pend')
    s = sub(s,'each remove_edge t.trace;\n      [||]','each remove_edge t.trace;\n      0')
    s = re.sub(r'trace(\s*(?:=|<-)\s*)\[\|\|\]',r'trace\g<1>0',s)
    s = s.replace('Array.length f.old','width f.old').replace('f.old.(f.opos)','position f.old f.opos')
    s = s.replace('Array.length trace','width trace').replace('trace.(i)','(position trace i)')
    if method == 'masks':
        s = sub(s,'let any_signaled trace = signaled_from trace 0','''let any_signaled trace =
  let r = !owners.(trace) in r.live_bits land r.signaled_bits <> 0''')
    s = sub(s,'edge.action <- PutForce (installed,v)','write_action edge (PutForce (installed,v))')
    s = re.sub(r'demand.action <- (Forced [^\n]+?)(\);|\n)',r'write_action demand (\1)\2',s)
    s = re.sub(r'\b(x|demand)\.(live|action|signaled|hist) <- (\w+)',r'write_\2 \1 \3',s)
    s = re.sub(r'\b(x|edge|demand|a\.\(i\))\.(id|source|target|action|live|signaled|hist)\b(?!\.space)',
               r'(read_\2 \1)',s)
    return s


if __name__ == '__main__':
    import sys
    main(int(sys.argv[1]),sys.argv[2],sys.argv[3],methods,variant,True)
