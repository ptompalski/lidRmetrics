# Phase 2 Windows benchmarks

Measured on 2026-12-12 using two installed builds of lidRmetrics 0.1.5.
The timing baseline was Phase 1 at `b45fb7d`. The candidate used the Phase 2
workspace changes on top of that commit. Each timed case first compared
the installed build against the pinned R source at
`aa9f66f957f99b4e938ff874e52936d79e6f3452`.

Both runs used the same Windows x64 machine (build 26300), Intel Core
i5-13600K (14 physical and 20 logical cores), R 4.6.1 ucrt, Rtools45/GCC
14.3.0 and Rcpp 1.1.2. Key runtime dependencies were lidR 4.3.3, Lmoments
1.3-2, data.table 1.18.6.1, terra 1.9-60, bench 1.1.4 and ps 1.9.3.
Both runs used one lidR thread, one data.table thread and a sequential
future plan.

The sequential runs used `Rscript --vanilla benchmarks/benchmark.R full`
with five timed trials per case following parity preflight. The vector
cases used the same seed and 2,000 or 40,000 points. Set 1 used its default
parameters, including no height cutoff, thresholds of 2 and 5 m, a 1 m
dispersion layer and 10 canopy intervals. Megaplot used 81,590 points at
20 m pixel resolution. The 32,000-point catalog workload includes I/O
and GeoTIFF output. Input seeds and other workloads are described in the
[benchmark instructions](README.md).

| Workload | Phase 1 median (ms) | Phase 2 median (ms) | Speedup | Phase 1 R allocation (MB) | Phase 2 R allocation (MB) |
| --- | ---: | ---: | ---: | ---: | ---: |
| Vector basic | 0.0092 | 0.0132 | 0.70× | 0 | 0 |
| Vector percentiles | 0.202 | 0.0599 | 3.37× | 0.0325 | 0.000216 |
| Vector percabove | 0.0338 | 0.0341 | 0.99× | 0 | 0 |
| Vector canopy density | 0.0918 | 0.0636 | 1.44× | 0.0482 | 0 |
| Vector dispersion | 0.520 | 0.308 | 1.69× | 0.169 | 0.0250 |
| Vector L-moments | 0.168 | 0.122 | 1.38× | 0.0160 | 0 |
| Vector set 1, 2,000 points | 1.618 | 0.913 | 1.77× | 0.376 | 0.137 |
| Vector set 1, 40,000 points | 14.990 | 5.422 | 2.76× | 7.002 | 2.370 |
| Megaplot pixel set 1 | 366.4 | 261.5 | 1.40× | 27.24 | 16.62 |
| Megaplot pixel set 2 | 547.8 | 528.7 | 1.04× | 38.97 | 28.34 |
| Megaplot pixel set 3 | 1,686.0 | 1,575.9 | 1.07× | 119.59 | 108.97 |
| Synthetic catalog set 2 | 1,615.2 | 1,542.1 | 1.05× | 25.11 | 20.71 |

Speedups use unrounded medians. Standalone basic was 4 µs slower in this
run, with timing IQRs of 2.4 µs and 6.3 µs. The 40,000-point set 1 case
had timing IQRs of 3.20 ms and 0.137 ms. Megaplot set 1 had timing IQRs of
81.6 ms and 29.5 ms. The catalog median changed by 73 ms and timing IQRs
were 46 ms and 295 ms, so the catalog timing result is inconclusive.
The [paired results](phase2-windows.csv) include all 43 cases, including
the larger standalone runs.

R allocation is decimal MB from a single profiled call with
`bench::mark()`. Native allocations are outside that measurement. An
isolated process for each build ran
`Rscript --vanilla benchmarks/benchmark.R full vector-set1-density-100 --peak-only`.
Peak working set was 452.0 MiB on Phase 1 and 438.1 MiB on Phase 2, a
3.1% reduction in this measurement. Both peaks include input setup and
loaded libraries.

## Numerical agreement

All 43 cases passed for both builds, including output types, names and
order, counts, warnings and special values. The largest Phase 2 absolute
difference was `3.526345882e-13` in the synthetic set 3 raster at 50 m
resolution. The largest relative difference was `1.048168748e-10` in
the Megaplot set results. Finite values met the comparison tolerance of
`1e-10 + 1e-8 * abs(reference)`.

Local raw trials and metadata are in `results/full-1167c65574eb1/`
(Phase 1) and `results/full-538811d54845/` (Phase 2). Isolated peak
metadata are in `results/peak-full-c4c85ac47c7d/` and
`results/peak-full-f3c0741e261d/` in the same order.
