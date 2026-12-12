# Phase 3 Windows benchmarks

Measured on 2026-12-12 using installed builds of lidRmetrics 0.1.5. The
timing baseline was Phase 2 at `63a8d73`. The candidate used the Phase 3
workspace changes on top of that commit. Before timing each workload, the
driver compared the installed package against the pinned R implementation
at `aa9f66f957f99b4e938ff874e52936d79e6f3452`.

Both builds used Windows x64 (build 26300), an Intel Core i5-13600K
(14 physical and 20 logical cores), R 4.6.1 ucrt, Rtools45/GCC 14.3.0,
Rcpp 1.1.2, lidR 4.3.3, Lmoments 1.3-2, data.table 1.18.6.1,
terra 1.9-60, bench 1.1.4 and ps 1.9.3. Runs used one lidR thread,
one data.table thread, a sequential future plan and UTC.

The runs used `Rscript --vanilla benchmarks/benchmark.R full`, with five
timed repetitions after parity preflight. Vector calls used 2,000 points
at 5 points/m² or 40,000 points at 100 points/m². The VCI case used a
0.5 m layer thickness and a 30 m upper cutoff. The other return and
profile cases used the public defaults. Megaplot used 81,590 points and
20 m pixels. The synthetic catalog case includes input reads, decompression,
grouping, merging and GeoTIFF output. Seeds and workload details are in
the [benchmark instructions](README.md).

R allocations are decimal MB from one profiled invocation with
`bench::mark()`. Native allocations require a process-level measurement.
The isolated peak measurement used
`Rscript --vanilla benchmarks/benchmark.R full vector-set2-density-100 --peak-only`
with Windows peak working set from `ps`. Both peaks include input setup
and loaded libraries.

| Workload | Phase 2 median (ms) | Phase 3 median (ms) | Speedup | Phase 2 R allocation (MB) | Phase 3 R allocation (MB) |
| --- | ---: | ---: | ---: | ---: | ---: |
| Echo | 0.0707 | 0.0127 | 5.57× | 0.161 | 0 |
| Echo2 | 0.616 | 0.0627 | 9.82× | 0.105 | 0 |
| Interval | 0.281 | 0.0476 | 5.90× | 0.0407 | 0 |
| LAD | 0.577 | 0.0817 | 7.07× | 0.0687 | 0.00118 |
| Dispersion with entropy | 0.283 | 0.141 | 2.01× | 0.0250 | 0.000888 |
| Dispersion with entropy and VCI | 0.425 | 0.504 | 0.84× | 0.0756 | 0.00298 |
| Set 1, 40,000 points | 5.820 | 4.266 | 1.36× | 2.370 | 0.00442 |
| Set 2, 40,000 points | 9.345 | 4.714 | 1.98× | 7.857 | 0.00586 |
| Megaplot pixel set 1 | 267.9 | 164.3 | 1.63× | 16.620 | 11.076 |
| Megaplot pixel set 2 | 453.0 | 208.3 | 2.18× | 28.344 | 11.484 |
| Megaplot pixel set 3 | 1,626.0 | 1,424.5 | 1.14× | 108.970 | 92.109 |
| Synthetic catalog set 2 | 1,559.3 | 1,473.7 | 1.06× | 20.755 | 13.534 |

Speedups use unrounded medians. The 40,000-point set 2 timing IQRs were
3.624 ms and 0.591 ms. Megaplot set 2 IQRs were 50.4 ms and 33.4 ms.
The dispersion case with VCI had a median 0.079 ms slower, within IQRs
of 0.115 ms and 0.130 ms. The catalog timing changed by 85.6 ms, within
IQRs of 286.8 ms and 271.1 ms. These two timing differences are
inconclusive. The isolated 40,000-point set 2 call reached 448.4 MiB and
445.2 MiB peak working set, respectively. The [paired CSV](phase3-windows.csv)
records timings, allocations, and numerical differences for all workloads.

## Numerical agreement

All 49 workloads passed on both builds. The largest Phase 3 absolute
difference was `3.526345882e-13` in the synthetic set 3 raster at 50 m.
The largest relative difference was `1.048168748e-10` in the Megaplot
set 1 and set 2 rasters. Finite values met the comparison tolerance of
`1e-10 + 1e-8 * abs(reference)`. Counts, schema, special values and
preflight warnings matched exactly.

Local raw trials and metadata are in `results/full-95ecf202598/`
(Phase 2) and `results/full-8ce828764c51/` (Phase 3). Isolated peak
metadata are in `results/peak-full-e2a81f2762df/` and
`results/peak-full-c82067767946/` in the same order.
