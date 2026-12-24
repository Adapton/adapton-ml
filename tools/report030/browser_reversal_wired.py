"""Compare independent memo leaves, fixed handles and Incremental."""
import browser_reversal_leaves as base

methods = ['leaf', 'wired', 'tree', 'level']


def code(kind):
    s = base.code(kind)
    module = (base.matched.suite.folder/'polished/wired.ml').read_text()
    trial = 'let trial mode n k seed rep inc ='
    key = 'if args.(5)="leaf" then Eager.build'
    check = 'let ys=inspect()in'
    assert all(s.count(marker)==1 for marker in [trial,key,check])
    s = s.replace(trial, 'module Wired = struct\n'+module+'\nend\n'+trial)
    s = s.replace(key, '''if args.(5)="wired" then Wired.build ~all:false reverse
      else if args.(5)="tree" then Wired.build ~all:true reverse
      else '''+key)
    return s.replace(check, '''if args.(5)="wired" || args.(5)="tree" then (
    assert (!calls= !count+e);
    if e=0 then (
      let nodes,_=graph_size() in
      let expected=if args.(5)="wired" then 7* !count-3 else 5* !count-2 in
      assert(nodes=expected && (stats()).misses=2* !count-1)));
    '''+check)


if __name__ == '__main__':
    base.matched.suite.main('reverse', methods=methods, generator=code)
    base.matched.native(methods,code)
    base.space(methods,code)
