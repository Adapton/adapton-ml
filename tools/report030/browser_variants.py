"""Compare stream, filtered runs, fixed wiring and a bulk-tail merge."""
from pathlib import Path
import sys
from browser_prefix import source as baseline
from browser_sort import main


def source():
    text = baseline()
    def change(before, after):
        nonlocal text
        assert text.count(before) == 1, before
        text = text.replace(before, after)

    variants = Path(__file__).with_name('prefix_variants.ml').read_text()
    change('let checking =', variants + '\nlet checking =')
    change('|"adapton"->run false', '|"adapton"|"runs"|"buffered"|"fixed"|"fast"->run false')
    change('|_->thunk name Filter.sort', '''|_ when args.(3)="fixed" || args.(3)="fast" ->
      Runs.wire name tree (stop()) (args.(3)="fast")
   |_ when args.(3)="runs" -> thunk name Runs.sort (stop(),tree)
   |_ when args.(3)="buffered" -> thunk name Buffered.sort (stop(),tree)
   |_->thunk name Filter.sort''')
    # Only count in untimed verification passes. Stock already records
    # chunkMerged. For array merges count slots written, excluding aliases.
    change('  Array.init (m+n)', '''  if args.(4)="check" then Counters.add "chunkMerged" (m+n);
  Array.init (m+n)''')
    change(' let times =', ' let opening = ref 0 in\n let times =')
    change('     let actual =', '''     if i=0 then opening := Counters.get "chunkMerged";
     let actual =''')
    change('publish (Buffer.contents b)', '''publish (Printf.sprintf "%d %d|" !opening
     (Counters.get "chunkMerged" - !opening) ^ Buffer.contents b)''')
    # Keep ordinary Incremental in the job. Vary only the merge loop
    # in its matched structural control.
    change('|"structural"->run true', '|"structural"|"peer-fast"->run true')
    change('if args.(3)="structural" then', 'if args.(3)="structural" || args.(3)="peer-fast" then')
    change('~f:(First.join () ())', '~f:(if args.(3)="peer-fast" then Runs.merge else First.join () ())')
    return text


if __name__ == '__main__':
    demand = sys.argv[1]
    assert demand in ('10','25')
    print('PREFIX', demand)
    methods = ['adapton','structural','runs','fixed','fast']
    if sys.argv[2:] == ['--buffer']:
        methods = ['adapton','incremental','structural','buffered','runs']
    elif sys.argv[2:] == ['--matched']:
        methods = ['adapton','structural','fixed','fast','peer-fast']
    elif sys.argv[2:]:
        raise SystemExit('expected --buffer or --matched')
    main(source, demand, methods)
