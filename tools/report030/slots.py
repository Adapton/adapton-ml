"""Compare registered and private fixed leaf slots, with and without symbols."""
from leaves import variant as named, folder, sub, main

methods = ['direct', 'bits', 'labelled', 'slots', 'slotbits', 'peer']


def variant(method):
    assert method in methods
    if method in ('direct', 'bits', 'peer'):
        return named(method)
    indexed = method != 'slots'
    s = named('bits' if indexed else 'direct')
    code = (folder/'private_slots.ml').read_text()
    if indexed:
        code = sub(code, 'N_thunk { body;', 'N_thunk { signaled_bits=0; groups=[||]; body;')
    if method == 'labelled':
        code = sub(code, 'name = nowhere.name', 'name = Symbol.nat (n+1+_i)')
    s = sub(s, '  let leaves = Array.mapi (fun i s -> make (n+1+i) leaf s) sources in', code)
    # The normal registry walk cannot see private slots. Check them through
    # their handles and require both directions of every row connection.
    validate = '            check_bits (thunk_of x.target);\n' if indexed else ''
    s = sub(s, '            assert (x.live && not x.signaled', f'''{validate}            assert (x.target.nreaders=1 && x.target.readers.(0)==x);
            assert (x.source == target h);
            assert (x.live && not x.signaled''')
    s = sub(s, '    step := 1;', '''    assert (ST.length !g.slots = registered + rows);
    step := 1;''')
    return s


if __name__ == '__main__':
    import sys
    main(int(sys.argv[1]), int(sys.argv[2]), methods, variant)
