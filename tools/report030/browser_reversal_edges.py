"""Use the Report 33 Bound and Fixed engines without changing src/."""
import browser_reversal_wired as wired
import scope_links

methods = ['tree','bound','fixed','level']


def engine(method):
    # Reuse the actual engine generated for the scope trial, stopping
    # before the scope-specific client and its equality optimizations.
    text = scope_links.variant(method)
    start = text.index('module Trial = struct\n')+len('module Trial = struct\n')
    end = text.index('let demand_done handle proj =',start)
    client = (scope_links.folder/'polished/fixed_reversal.ml').read_text()
    return 'module '+method.capitalize()+' = struct\n'+text[start:end]+client+'\nend\n'


def code(kind):
    s = wired.code(kind)
    sub = scope_links.sub
    marker = 'let trial mode n k seed rep inc ='
    s = sub(s,marker,engine('bound')+engine('fixed')+marker)
    s = sub(s,' set_mode (if mode="check"', ''' (match args.(5) with
    | "bound" -> Bound.set_mode (if mode="check" then Bound.Performance else Bound.Timing)
    | "fixed" -> Fixed.set_mode (if mode="check" then Fixed.Performance else Fixed.Timing)
    | _ -> ());
 set_mode (if mode="check"''')
    key = 'if args.(5)="wired" then Wired.build'
    s = sub(s,key,'''if args.(5)="bound" then Bound.build reverse
      else if args.(5)="fixed" then Fixed.build reverse
      else '''+key)
    return sub(s,'let ys=inspect()in','''(match args.(5) with
      | "bound" -> assert (!calls= !count+e); Bound.validate !count
      | "fixed" -> assert (!calls= !count+e); Fixed.validate !count; Fixed.check_reuse (e=0)
      | _ -> ());
    let ys=inspect()in''')


if __name__ == '__main__':
    base = wired.base
    base.matched.suite.main('reverse', methods=methods, generator=code)
    base.matched.native(methods,code)
    base.space(methods,code)
