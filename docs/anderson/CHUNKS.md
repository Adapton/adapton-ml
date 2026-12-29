# Chunk sizes

Two objectives matter. **Total** is median elapsed time for startup and 16 edits. **Cross-over** is the first edit from which median cumulative time stays below Fresh through edit 16. A zero means a lead from startup. Bold marks every tied minimum at full precision. The two objectives can favor different layouts.

Each randomized trial includes one Fresh replay (group 0) shared by all layouts. The number of inputs and logical positions edited stay fixed. Every answer is checked against the size sweep. Each changed chunk is copied and reevaluated in full. Per-edit time is the median of trial means excluding startup. All timing columns use medians, so the total need not equal the sum of the displayed components.

There are six trials at 65,536 units and three at 1,048,576. Small differences are sensitive to system load. See [individual timings and execution order](chunk-traces.csv). Group size counts original 256-byte blocks or individual words.

## String fingerprint · 16 MiB

Fresh took 407.28 ms through edit 16.

| Bytes per chunk | Startup (ms) | Per edit (µs) | Total (ms) | Cross-over |
|---:|---:|---:|---:|---:|
| 256 | 225.92 | 18.53 | 226.24 | 9 |
| 512 | 117.69 | 14.72 | 117.93 | 4 |
| 1,024 | 70.82 | 12.58 | 71.02 | 2 |
| 2,048 | 50.94 | 12.61 | 51.13 | 2 |
| 4,096 | 39.33 | 15.35 | 39.56 | **1** |
| 8,192 | 35.65 | 21.79 | 36.03 | **1** |
| 16,384 | 32.89 | 38.42 | 33.50 | **1** |
| 32,768 | 31.67 | 68.40 | **32.79** | **1** |
| 65,536 | 30.84 | 127.52 | 32.84 | **1** |
| 131,072 | 31.45 | 252.19 | 35.43 | **1** |
| 262,144 | 30.33 | 492.25 | 38.19 | **1** |

## String fingerprint · 256 MiB

Fresh took 6,325.08 ms through edit 16.

| Bytes per chunk | Startup (ms) | Per edit (µs) | Total (ms) | Cross-over |
|---:|---:|---:|---:|---:|
| 256 | 4,392.65 | 22.08 | 4,393.01 | 11 |
| 1,024 | 1,313.44 | 18.58 | 1,313.73 | 3 |
| 4,096 | 664.95 | 21.60 | 665.29 | **1** |
| 16,384 | 506.02 | 43.23 | 506.71 | **1** |
| 65,536 | 466.66 | 124.76 | **468.65** | **1** |
| 262,144 | 463.41 | 465.55 | 470.86 | **1** |
| 1,048,576 | 450.65 | 1,869.56 | 480.89 | **1** |

## Spellcheck · 65,536 words

Fresh took 1,223.60 ms through edit 16.

| Words per chunk | Startup (ms) | Per edit (µs) | Total (ms) | Cross-over |
|---:|---:|---:|---:|---:|
| 1 | 286.51 | 9.38 | 286.67 | 3 |
| 2 | 171.15 | 73.69 | 172.33 | 2 |
| 4 | 122.61 | 9.78 | 122.77 | **1** |
| 8 | 94.35 | 13.87 | 94.56 | **1** |
| 16 | 84.64 | 22.60 | 85.00 | **1** |
| 32 | 78.68 | 38.83 | 79.29 | **1** |
| 64 | 76.31 | 72.72 | **77.46** | **1** |
| 128 | 75.42 | 143.55 | 77.71 | **1** |
| 256 | 74.36 | 288.58 | 79.00 | **1** |
| 512 | 74.45 | 569.65 | 83.56 | **1** |
| 1,024 | 74.10 | 1,133.57 | 92.24 | **1** |

## Spellcheck · 1,048,576 words

Fresh took 19,628.60 ms through edit 16.

| Words per chunk | Startup (ms) | Per edit (µs) | Total (ms) | Cross-over |
|---:|---:|---:|---:|---:|
| 1 | 5,485.79 | 11.62 | 5,485.98 | 4 |
| 4 | 2,185.56 | 14.19 | 2,185.82 | **1** |
| 16 | 1,416.52 | 27.42 | 1,416.95 | **1** |
| 64 | 1,275.42 | 82.36 | 1,276.67 | **1** |
| 256 | 1,276.00 | 292.29 | 1,280.69 | **1** |
| 1,024 | 1,190.18 | 1,154.96 | **1,208.66** | **1** |
| 4,096 | 1,173.35 | 4,600.47 | 1,246.14 | **1** |
