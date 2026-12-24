"""Hold the reversal driver fixed and add one eager reduce_up client."""
import browser_more as suite

original = suite.code


def code(kind):
    assert kind == 'reverse'
    source = original(kind)
    marker = 'let trial mode n k seed rep inc ='
    module = (suite.folder/'polished/eager.ml').read_text()
    assert source.count(marker)==1
    source = source.replace(marker, 'module Eager = struct\n'+module+'\nend\n'+marker)
    old = 'if args.(5)="peer" then peer'
    assert source.count(old)==1
    source = source.replace('set_mode Timing;', 'set_mode (if mode="check" then Performance else Timing);')
    source = source.replace('let ys=inspect()in', '''if e=0 && args.(5)="eager" then (
     let nodes,_ = graph_size () in
     assert (nodes=5* !count-3 && (stats ()).misses= !count-1));
   let ys=inspect()in''')
    return source.replace(old, 'if args.(5)="eager" then Eager.build reverse else '+old)


if __name__ == '__main__':
    suite.main('reverse', methods=['adapton','eager','peer'], generator=code)
