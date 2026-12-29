# Speedup by input size

Each cell is the median Fresh / Adapton time ratio for the first 32 batches, excluding startup. Growth compares 262,144 to 16,384 for every row. A dash means the larger input was not measured.

| Case | 64 | 256 | 1,024 | 4,096 | 16,384 | 65,536 | 262,144 | 1,048,576 | Growth |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| List contraction | 0.328× | 0.913× | 2.493× | 7.480× | 18.081× | 23.289× | 238.783× | 442.646× | 13.21× |
| BST filter | 0.330× | 0.942× | 2.825× | 6.067× | 18.424× | 35.466× | 215.639× | 486.501× | 11.70× |
| Local material | 0.061× | 0.076× | 0.070× | 0.071× | 0.052× | 0.032× | 0.038× | — | 0.74× |
| Global light | 0.037× | 0.034× | 0.030× | 0.026× | 0.015× | 0.010× | 0.012× | — | 0.80× |
| Clustered RC | 0.108× | 0.371× | 1.181× | 3.480× | 11.131× | 48.933× | 181.009× | — | 16.26× |
| Scattered RC | 0.065× | 0.167× | 0.360× | 0.596× | 2.565× | 9.977× | 31.382× | — | 12.23× |
| Random RC | 0.108× | 0.351× | 1.125× | 3.019× | 11.243× | 20.561× | 188.396× | — | 16.76× |
| Forest cut/link | 0.261× | 0.657× | 1.841× | 1.345× | 12.730× | 28.878× | 128.924× | — | 10.13× |
| Nearest mark | 0.494× | 1.333× | 3.941× | 2.065× | 21.472× | 83.604× | 267.933× | — | 12.48× |
| Mixed path | 0.065× | 0.220× | 0.649× | 2.197× | 5.961× | 17.779× | 71.588× | — | 12.01× |
| Connectivity | 0.427× | 1.173× | 3.504× | 11.370× | 32.594× | 127.500× | 478.166× | — | 14.67× |
| MSF insertion | 0.589× | 1.722× | 4.880× | 11.296× | 32.536× | 136.226× | 450.849× | — | 13.86× |
| Minimum cut | 0.627× | 1.768× | 3.946× | 10.962× | 32.498× | 133.665× | 434.468× | — | 13.37× |
| Two-respecting cut | 0.230× | 0.624× | 1.700× | 5.242× | 13.624× | 49.310× | 138.394× | — | 10.16× |
| List splice | 0.091× | 0.115× | 0.343× | 0.318× | 0.322× | 0.253× | 0.283× | — | 0.88× |
| Forest roots | 0.132× | 0.539× | 1.907× | 5.548× | 19.611× | 105.490× | 425.471× | — | 21.70× |
| LCA | 0.560× | 2.090× | 7.288× | 26.616× | 28.724× | 487.959× | 1,841.182× | — | 64.10× |
| Bipartite window | 0.277× | 0.554× | 1.801× | 5.873× | 18.491× | 46.704× | 23.369× | — | 1.26× |
| Cycle-free window | 0.255× | 0.688× | 2.251× | 8.214× | 28.251× | 123.888× | 415.578× | — | 14.71× |
| Greedy tree | 0.206× | 0.598× | 1.285× | 1.310× | 7.269× | 12.750× | 121.214× | 566.691× | 16.67× |
| Randomized tree | 0.183× | 0.441× | 1.332× | 0.832× | 4.580× | 9.713× | 114.058× | 293.872× | 24.90× |

## Cross-over at 16,384

| Case | First sustained lead | Batches observed |
|---|---:|---:|
| List contraction | 476 | 1024 |
| BST filter | 520 | 1024 |
| Local material | Unreached | 32 |
| Global light | Unreached | 32 |
| Clustered RC | 611 | 1024 |
| Scattered RC | 711 | 1024 |
| Random RC | 621 | 1024 |
| Forest cut/link | 636 | 1024 |
| Nearest mark | 576 | 1024 |
| Mixed path | 640 | 1024 |
| Connectivity | 730 | 1024 |
| MSF insertion | 612 | 1024 |
| Minimum cut | 616 | 1024 |
| Two-respecting cut | 410 | 1024 |
| List splice | Unreached | 32 |
| Forest roots | Unreached | 32 |
| LCA | Unreached | 32 |
| Bipartite window | Unreached | 1024 |
| Cycle-free window | 747 | 1024 |
| Greedy tree | 457 | 1024 |
| Randomized tree | 419 | 1024 |
