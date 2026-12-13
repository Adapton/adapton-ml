#!/usr/bin/env python3
"""A profile of the repairs alone, from `perf script` output (recorded with call stacks): only the samples whose stack
is in the timed part of a repair, under the removal (chunk_remove) or the force of the output (the engine's force), each
counted for the function it was in (self time), and grouped by kind of work. The bench's check of each result (a sort
from scratch, outside the clock), the read-back of the output's values, and the plain sorts are left out.

  perf script -i perf.data | python3 tools/report96/profile.py NAME > profile-NAME.json"""
import collections, json, re, sys

name = sys.argv[1]
INSIDE = re.compile(r"chunk_remove|force_named|Engine\.force|adapton_rs::force\b|Engine\.repair|Engine\.evaluate|adapton_rs::repair|adapton_rs::evaluate")
OUTSIDE = re.compile(r"sorted_without|chunk_tree_vals|plain_sort|is_prefix|want_remove|lazy_prefix|pure_tree|plain_reduce|plain_min|merge_into")
KINDS = [
    ("compare values", r"compare_val|caml_compare|caml_equal|PartialEq|eq_dyn|same_value|::cmp\b|Symbol.*compare|compare_"),
    ("persistent maps", r"im_rc|hamt|OrdSet|btree|Stdlib\.Map|Stdlib__Map|Stdlib\.Set|Stdlib__Set|camlStdlib__Map|camlStdlib__Set|\bMap\.|\bSet\."),
    ("allocation and GC", r"caml_.*alloc|do_some_marking|pool_sweep|oldify|caml_major|caml_minor|caml_empty_minor|mark_slice|sweep|malloc|free|drop|dealloc|realloc|caml_modify|memcpy|memmove"),
    ("leaf sorts", r"sort"),
    ("the merge", r"chunk_merge|Level_tree\.loop|chunk_boundary|nat_le"),
    ("calls and closures", r"caml_apply|caml_c_call|caml_tuplify|caml_curry|caml_callback"),
]
self_counts, kinds, total, inside = collections.Counter(), collections.Counter(), 0, 0
block = []

def flush():
    global total, inside
    frames = [l.strip() for l in block[1:] if l.strip()]
    if not frames: return
    total += 1
    syms = [re.sub(r"\+0x[0-9a-f]+$", "", f.split(None, 1)[1].rsplit(" (", 1)[0]) if " " in f else f for f in frames]
    if not any(INSIDE.search(s) for s in syms) or any(OUTSIDE.search(s) for s in syms): return
    inside += 1
    leaf = syms[0]
    self_counts[leaf] += 1
    kinds[next((k for k, rx in KINDS if re.search(rx, leaf)), "other")] += 1

for line in sys.stdin:
    if line.strip() == "":
        flush(); block = []
    else:
        block.append(line.rstrip("\n"))
flush()
top = [{"function": f, "share": round(100 * c / max(inside, 1), 2)} for f, c in self_counts.most_common(30)]
json.dump({"name": name, "samples": total, "in_repairs": inside, "kinds": {k: round(100 * c / max(inside, 1), 2) for k, c in kinds.most_common()},
           "top": top}, sys.stdout, indent=1)
