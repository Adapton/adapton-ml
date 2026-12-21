# Follow a type error through three edits

Run this small example from the repository root. It uses the same checker as the standard’s `typecheck` experiment with the first three edits. Eight pairs give sixteen definitions. Each `b` uses its corresponding `a` and the preceding `b`, starting with zero.

```sh
dune exec experiments/typecheck.exe -- history typecheck small 8 0 0:same,0:new,0:orig history.json
```

Read the first two entries of each answer. The checker encodes each definition as `100 × type code + error count`. Int has code 0 and Float has code 1.

| Demand | Definition of `a0` | `a0`, `b0` | What changed |
|---|---|---|---|
| Initial | `0` | `0, 0` | Both are integers. |
| Same type | `0 + 1000` | `0, 0` | The expression changed, but its type stayed Int. |
| New type | `1.5` | `100, 1` | Integer addition flags the Float operand. Its result is still Int. |
| Restore | `0` | `0, 0` | The error disappears. |

The driver writes the graph history to `history.json`.

## Read the implementation

Read `check_def`, `step` and `edit` together. The first looks up variables through `H.find`. The second adds a binding. The third replaces a loop step before demanding the root again.

- [Type checker](experiments/typecheck.ml) · [Hash trie](src/hash_trie.ml)
- [Loop](src/loop.ml)
- [List trees and merge sort](experiments/listtree.ml)
- [Chunking and trie grid](experiments/grid.ml)
- [QuickHull and mergeSort checkpoint driver](experiments/checkpoints.ml)
- [Agreement runner](.github/workflows/ci.yml)
- [Balanced merge sort](experiments/consensus.ml) · [Counter probe](test/counts_v8.ml)

The checkpoint driver executes bounded plans. QuickHull removes point 6 and restores it. The sort changes one key and restores it. Check [the settled frames](https://github.com/Adapton/adapton-consensus/blob/v8/standard/settled-v8.md) to see why a new version can still contain an equal value.

The [shared manifest](https://github.com/Adapton/adapton-consensus/blob/main/experiments.json) also covers two rename workloads and scope changes. The [trie grid](https://github.com/Adapton/adapton-consensus/blob/main/standard/general-chunking.md) varies the chunk boundaries and the branching layout. [Watch type checking after an edit](https://adapton.github.io/adapton-reports/026/#movie).
