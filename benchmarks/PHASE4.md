# Phase 4 Windows benchmarks

Measured on 2026-12-12 with lidRmetrics 0.1.5. The timing baselines were
the original R implementation at `aa9f66f957f99b4e938ff874e52936d79e6f3452`
and Phase 3 with the echo2 correction at `6599eb0`. The candidate was the
Phase 4 working tree on `6599eb0`.

All builds ran on Windows x64 (build 26300), an Intel Core i5-13600K
(14 physical and 20 logical cores) and R 4.6.1 ucrt. The native builds
used Rtools45/GCC 14.3.0 and Rcpp 1.1.2. Dependency versions included
lidR 4.3.3, Lmoments 1.3-2, data.table 1.18.6.1, terra 1.9-60,
rlas 1.10.1, ForestTools 1.0.3, future 1.83.0, bench 1.1.4, and ps 1.9.3.
Runs used one lidR thread, one data.table thread, a sequential future
plan and UTC.

Each build ran `Rscript --vanilla benchmarks/benchmark.R full` with five
timed repetitions after parity preflight. The original R build used
`LIDRMETRICS_BENCH_ECHO2=legacy`. Both native builds used the independent
count by actual return number to verify the previously approved echo2
correction. Vector cases timed calls on prepared vectors with 2,000 or
40,000 points. The Megaplot cases used 81,590 points and 20 m pixels.
The catalog case used 32,000 points across four LAZ files and includes
input reads, decompression, grouping, merging and GeoTIFF output.

`bench::mark()` measured R allocations in one profiled call. The isolated
40,000-point set 2 run used `full vector-set2-density-100 --peak-only` and
recorded Windows peak working set with `ps`, including process setup and
loaded libraries. Workload seeds, parameters and parity rules are in the
[benchmark instructions](README.md).

## Full-run timings

| Workload | Original R median (ms) | Phase 3 median (ms) | Phase 4 median (ms) | Speedup over Phase 3 | R allocation in MB, original / Phase 3 / Phase 4 |
| --- | ---: | ---: | ---: | ---: | ---: |
| Set 1, 2,000 points | 2.525 | 0.333 | 0.283 | 1.18× | 0.440 / 0.00442 / 0.00324 |
| Set 2, 2,000 points | 3.627 | 0.464 | 0.235 | 1.98× | 0.708 / 0.00586 / 0.00351 |
| Set 1, 40,000 points | 18.048 | 4.039 | 2.740 | 1.47× | 8.282 / 0.00442 / 0.00324 |
| Set 2, 40,000 points | 23.016 | 4.373 | 2.545 | 1.72× | 13.770 / 0.00586 / 0.00351 |
| Synthetic pixel set 2 | 137.8 | 121.4 | 141.7 | 0.86× | 4.715 / 1.919 / 1.910 |
| Megaplot pixel set 1 | 398.1 | 148.5 | 140.1 | 1.06× | 29.883 / 11.076 / 10.893 |
| Megaplot pixel set 2 | 548.8 | 213.2 | 182.5 | 1.17× | 41.608 / 11.484 / 11.118 |
| Synthetic catalog set 2 | 1,460.2 | 1,498.1 | 2,012.8 | 0.74× | 26.252 / 13.494 / 13.409 |

At 40,000 points, the Phase 3 and Phase 4 timing IQRs were 0.218 and
0.190 ms for set 1, and 0.102 and 0.790 ms for set 2. Each Megaplot
median improved by less than its Phase 4 IQR (24.1 and 49.4 ms).
The synthetic pixel set 2 median increased by 20.3 ms, within the Phase 4
IQR of 47.0 ms. The isolated 40,000-point set 2 peak working set was
446.0 MiB for Phase 3 and 436.3 MiB for Phase 4. The
[three-build CSV](phase4-windows.csv) records the five-trial medians,
IQRs, ranges, R allocations and parity diagnostics for all workloads.

## Focused catalog comparison

The full-run Phase 4 catalog median was 0.515 s higher than Phase 3.
The focused comparison ran
`Rscript --vanilla benchmarks/benchmark.R full catalog-set2` in four fresh
R processes on the same builds. The second pair reversed the build order.
Each process ran five timed repetitions after parity preflight.

| Run order | Build | Median (s) | IQR (s) | Range (s) |
| ---: | --- | ---: | ---: | ---: |
| 1 | Phase 4 | 1.423 | 0.135 | 1.293–1.582 |
| 2 | Phase 3 | 1.458 | 0.117 | 1.328–1.512 |
| 3 | Phase 3 | 1.379 | 0.236 | 1.283–1.553 |
| 4 | Phase 4 | 1.427 | 0.163 | 1.325–1.601 |

The medians changed direction across pairs and the trial ranges overlapped.
All four runs passed parity. The focused comparison gives no clear catalog
timing difference. Raw runs in order are `results/full-114f037544090/`,
`results/full-9d3c48567b/`, `results/full-11cf4620e1a0d/` and
`results/full-9bf023342770/`.

### Comparison with the original R build

A follow-up used the same focused workload and reversed the build order
between pairs. Each fresh R process ran its corresponding parity
preflight and five timed repetitions.

| Run order | Build | Median (s) | Range (s) |
| ---: | --- | ---: | ---: |
| 1 | Original R | 1.215 | 1.175–1.260 |
| 2 | Phase 4 | 1.168 | 1.109–1.305 |
| 3 | Phase 4 | 1.146 | 1.102–1.327 |
| 4 | Original R | 1.217 | 1.170–1.263 |

All four preflights passed. Phase 4's medians were 4–6% lower in these
pairs, with overlapping trial ranges. The 0.553 s increase in the full
run did not recur. Raw runs in order are `results/full-e1487f82344/`,
`results/full-dd381818d0b/`, `results/full-10da4556a7b38/` and
`results/full-134405086f2e/`.

Separate stage timings used one warmup and five repetitions on each
build, recording elapsed time before and after opening the catalog,
calling catalog `pixel_metrics()` and writing the final GeoTIFF. The
median catalog `pixel_metrics()` call accounted for 1.20 s of a 1.22 s
median total for original R and 1.13 s of a 1.14 s median total for
Phase 4. This stage includes LAZ reads and decompression, chunk and
pixel processing, and raster assembly. The stage timings leave the
metric kernels and the surrounding work combined. The original full
run recorded total elapsed time, so the source of its larger gap remains
undetermined. Local stage trials are in `results/catalog-stages-original.csv`
and `results/catalog-stages-phase4.csv`.

## Numerical agreement

All 49 workloads passed on all three builds with their corresponding
echo2 references. The largest Phase 4 absolute deviation was
`3.526345882e-13` for the synthetic set 3 raster at 50 m. The largest
relative deviation was `1.048168748e-10` for the Megaplot set 1 and 2
rasters. Counts, names, types, special values, raster geometry and
preflight warnings matched their references.

Local raw trials and metadata are in `results/full-2ecc3625722f/`
(original R), `results/full-993c1e4d202d/` (Phase 3) and
`results/full-a9a032b65fc9/` (Phase 4). The isolated peak runs are in
`results/peak-full-2f383e8e64a8/` and `results/peak-full-595c66d9275c/`.
