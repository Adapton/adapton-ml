"""Test bounded symbol reuse with the stock lazy stream in an isolated copy."""
from pathlib import Path
import shutil
import sys
from tempfile import TemporaryDirectory
import browser_sort
from browser_prefix import source as baseline


def instrument(src):
    marker = '(** A piece of text'
    assert src.count(marker)==1
    # Keep level and equality definitions. Replace just the constructors.
    src = src[:src.index(marker)] + src[src.index("(** The symbol's level"):]
    return src + '\n' + Path(__file__).with_name('prefix_names.ml').read_text()


def source():
    text = baseline()
    def change(before, after):
        nonlocal text
        assert text.count(before) == 1
        text = text.replace(before, after)
    change('|"adapton"->run false', '|"adapton"|"names"|"texts"->run false')
    change('let start = now()', '''let start = now()
let () = Symbol.start_names args.(3) checking''')
    change(' let times =', ' let initial = ref (0,0) in\n let times =')
    change('     let actual =', '''     if i=0 then initial := (!Symbol.requests, !Symbol.misses);
     let actual =''')
    change('publish (Buffer.contents b)', '''let req,miss = !initial in
     publish (Printf.sprintf "%d %d %d %d|" req miss
       (!Symbol.requests-req) (!Symbol.misses-miss) ^ Buffer.contents b)''')
    return text


if __name__ == '__main__':
    demand = sys.argv[1]
    assert demand in ('10','25')
    print('NAMES',demand)
    with TemporaryDirectory() as tmp:
        root = browser_sort.root
        build = Path(tmp)
        shutil.copytree(root/'src',build/'src')
        shutil.copy(root/'dune-project',build)
        for f in root.glob('*.opam'):
            shutil.copy(f,build)
        (build/browser_sort.directory).parent.mkdir(parents=True)
        symbol = build/'src/symbol.ml'
        symbol.write_text(instrument(symbol.read_text()))
        browser_sort.root = build
        browser_sort.main(source,demand,['adapton','structural','texts','names'], 'SYMBOLS')
