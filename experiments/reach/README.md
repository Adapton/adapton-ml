# Grid reachability after small edits

An experiment, inspired by **Gnome Dig**, a game written in Hazel during Hazel's livelits work. Each new Gnome Dig
level builds a reachability map with a frontier flood fill. It looks up a list for every in-bounds neighbour and
rebuilds lists on each visit, so it is quadratic on an open board: 21.7M interpreter steps for one level. Then every
frame with a dig or a step rebuilds the map from scratch, though only a few squares changed. Does Adapton fit?

## What runs

A board is N×N squares, open or wall (about a quarter walls); the answer is every open square reachable from the
top-left corner. An edit toggles one square, and the client wants the whole answer after each edit.

| Strategy | How |
|---|---|
| naive | From scratch, Gnome Dig's algorithm: visited is a list, searched for each neighbour; the frontier rebuilt by appending. |
| indexed | From scratch with a visited array and a queue. The honest baseline. |
| adapton | One cell per square. B×B tiles: a summary thunk per tile labels its squares by component within the tile; one join thunk unions components along tile borders; a projection thunk per tile picks its entry; an output thunk per tile gives its reachable squares. The client forces every output thunk. |
| standing | The same DAG as a `Standing` region: an input per square, `map`/`all` nodes, structural equality. |

Why tiles: reachability is cyclic (a square reaches its neighbour and back), so one memoized thunk per square over its
neighbours' thunks would force in a loop. The tiles keep the cycle inside a thunk body as an ordinary flood fill, and
the graph sees components, not squares.

Workloads, K = 16 edits each: **local**, 16 random squares toggled; **worst**, a wall down the middle column, one of
its squares opened and closed in turn, so half the board flips between reachable and unreachable on every edit.

## Run it

```sh
dune test                                   # the correctness check: all four answers equal after every edit,
                                            # random edit sequences on 4² to 16² boards (4,392 answers)
dune build --profile release experiments/reach && mkdir -p out
./_build/default/experiments/reach/reach.exe bench 16,32,64,128 16 5 16 out   # SIZES K ROUNDS TILE OUTDIR
python3 experiments/reach/plot.py out       # out/results.md and the SVGs
```

The `Grid reachability benchmark` workflow runs this for tiles 8 and 16 and puts the tables in its summary.

## Results (GitHub runner, run 52142634827)

"µs/edit" is the median over 5 rounds, averaged over edits 1..K. "Crossover" is the first edit count after which the
cumulative time (first build included) stays below indexed's through edit K; "never" means not within K = 16.

### Tile 16

| Crossover, local | Counts per edit, local |
|---|---|
| ![](crossover-local.svg) | ![](counts-local.svg) |
| **Crossover, worst** | **Counts per edit, worst** |
| ![](crossover-worst.svg) | ![](counts-worst.svg) |

### local: K=16 edits, median of 5 rounds

| Board | Tile | naive µs/edit | indexed µs/edit | adapton µs/edit | standing µs/edit | adapton first build µs | indexed vs adapton | crossover (adapton) | crossover (standing) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 16² | 16 | 364.3 | 3.0 | 20.1 | 8.1 | 77.0 | 0.15× | never | never |
| 32² | 16 | 7696.5 | 15.3 | 25.8 | 11.2 | 325.2 | 0.59× | never | never |
| 64² | 16 | 123873.9 | 91.0 | 90.9 | 66.7 | 1530.9 | 1.00× | never | never |
| 128² | 16 | 2032314.3 | 439.0 | 176.0 | 85.3 | 8786.9 | 2.49× | never | 12 |

Mean counts per edit (edits 1..K):

| Board | naive steps | indexed steps | adapton forces | reevaluated | created | dirtied | clean | standing evaluations |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| 16² | 39353 | 569 | 4.1 | 3.1 | 0.0 | 5.0 | 4.9 | 8.8 |
| 32² | 816284 | 2927 | 10.2 | 3.2 | 0.0 | 11.0 | 16.9 | 12.0 |
| 64² | 14100485 | 12104 | 36.1 | 5.1 | 0.0 | 35.0 | 65.0 | 24.1 |
| 128² | 221529874 | 48297 | 138.0 | 11.0 | 0.0 | 131.0 | 256.9 | 72.0 |

### worst: K=16 edits, median of 5 rounds

| Board | Tile | naive µs/edit | indexed µs/edit | adapton µs/edit | standing µs/edit | adapton first build µs | indexed vs adapton | crossover (adapton) | crossover (standing) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 16² | 16 | 253.7 | 2.5 | 17.4 | 6.7 | 71.0 | 0.15× | never | never |
| 32² | 16 | 4510.1 | 11.4 | 23.7 | 10.2 | 306.8 | 0.48× | never | never |
| 64² | 16 | 72267.6 | 66.2 | 87.9 | 69.6 | 1346.1 | 0.75× | never | never |
| 128² | 16 | 1230344.6 | 381.9 | 203.7 | 129.6 | 8616.0 | 1.88× | never | never |

Mean counts per edit (edits 1..K):

| Board | naive steps | indexed steps | adapton forces | reevaluated | created | dirtied | clean | standing evaluations |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| 16² | 29900 | 528 | 5.0 | 4.0 | 0.0 | 5.0 | 4.0 | 9.0 |
| 32² | 520256 | 2222 | 16.0 | 8.0 | 0.0 | 11.0 | 17.0 | 13.0 |
| 64² | 8816582 | 9130 | 64.0 | 26.0 | 0.0 | 35.0 | 71.0 | 31.0 |
| 128² | 138408331 | 36298 | 256.0 | 98.0 | 0.0 | 131.0 | 287.0 | 103.0 |

<details><summary>Tile 8</summary>

### local: K=16 edits, median of 5 rounds

| Board | Tile | naive µs/edit | indexed µs/edit | adapton µs/edit | standing µs/edit | adapton first build µs | indexed vs adapton | crossover (adapton) | crossover (standing) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 16² | 8 | 302.6 | 3.4 | 8.5 | 4.1 | 86.1 | 0.41× | never | never |
| 32² | 8 | 6098.5 | 16.7 | 19.3 | 9.3 | 364.1 | 0.86× | never | never |
| 64² | 8 | 106675.2 | 102.9 | 90.5 | 32.8 | 1514.2 | 1.14× | never | never |
| 128² | 8 | 1855509.9 | 500.3 | 1032.4 | 155.1 | 10648.0 | 0.48× | never | 16 |

Mean counts per edit (edits 1..K):

| Board | naive steps | indexed steps | adapton forces | reevaluated | created | dirtied | clean | standing evaluations |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| 16² | 39353 | 569 | 10.9 | 3.7 | 0.0 | 11.0 | 17.1 | 11.9 |
| 32² | 816284 | 2927 | 36.0 | 5.0 | 0.0 | 35.0 | 64.9 | 24.0 |
| 64² | 14100485 | 12104 | 142.1 | 15.1 | 0.0 | 131.0 | 256.9 | 72.1 |
| 128² | 221529874 | 48297 | 578.0 | 67.0 | 0.0 | 515.0 | 1024.8 | 264.0 |

### worst: K=16 edits, median of 5 rounds

| Board | Tile | naive µs/edit | indexed µs/edit | adapton µs/edit | standing µs/edit | adapton first build µs | indexed vs adapton | crossover (adapton) | crossover (standing) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 16² | 8 | 231.1 | 2.9 | 8.3 | 3.7 | 83.0 | 0.35× | never | never |
| 32² | 8 | 3890.3 | 13.4 | 21.0 | 10.4 | 341.2 | 0.64× | never | never |
| 64² | 8 | 66223.4 | 85.9 | 128.2 | 44.9 | 1518.0 | 0.67× | never | never |
| 128² | 8 | 1142341.9 | 421.7 | 570.2 | 209.9 | 10952.0 | 0.74× | never | never |

Mean counts per edit (edits 1..K):

| Board | naive steps | indexed steps | adapton forces | reevaluated | created | dirtied | clean | standing evaluations |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| 16² | 29900 | 528 | 16.0 | 8.0 | 0.0 | 11.0 | 17.0 | 13.0 |
| 32² | 520256 | 2222 | 64.0 | 26.0 | 0.0 | 35.0 | 71.0 | 31.0 |
| 64² | 8816582 | 9130 | 256.0 | 98.0 | 0.0 | 131.0 | 287.0 | 103.0 |
| 128² | 138408331 | 36298 | 1024.0 | 386.0 | 0.0 | 515.0 | 1151.0 | 391.0 |
</details>

## Conclusion

- **Gnome Dig's real problem is the list lookups, not the rebuild.** Indexed from scratch is 100× (16²) to 4,600×
  (128²) faster than naive. Fixing the visited set alone takes a 128² board from ~2 s to ~0.4 ms per rebuild.
- **Per edit, the tiled graph wins only on big boards.** With tile 16, adapton beats indexed per edit from 64² up
  (2.5× at 128², local) and standing does better (5.1×). On boards of 16² to 32², which is Gnome Dig's size, indexed
  from scratch is faster than any graph.
- **The first build is never repaid within K = 16** against indexed, except Standing at 128² (edit 12). The build costs
  about 20 indexed rebuilds. A game that plays hundreds of edits per level would cross over at 128²; at small sizes it
  never does.
- **Counts grow with the board, not with the edit.** A local edit reevaluates a handful of thunks, but the join thunk
  reruns over every tile, and the client's demand forces every tile's output: forces and clean reuses grow as
  (N/B)². That is sublinear in squares, but linear in tiles. Tile 8 at 128² shows the cost: 1,024 tiles and adapton
  slower than indexed.
- **The worst case is as expected.** Flipping half the board reachable reevaluates every output tile on that half;
  at 128² with tile 16, adapton is still 1.9× faster than indexed per edit, since the tile outputs are cheap maps.
- **Next steps if pursued:** a hierarchical join (tiles of tiles) to make the join logarithmic, and demand only the
  tiles the client draws (the screen), which is where change propagation would really pay.
