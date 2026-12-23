"""Compare stock, buffered streams and filtered runs with both peer cutoffs."""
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
    change('|"adapton"->run false', '|"adapton"|"runs"|"buffered"->run false')
    change('|_->thunk name Filter.sort', '''|_ when args.(3)="runs" -> thunk name Runs.sort (stop(),tree)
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
    return text


if __name__ == '__main__':
    demand = sys.argv[1]
    assert demand in ('10','25')
    print('PREFIX', demand)
    main(source, demand, ['adapton','incremental','structural','buffered','runs'])
