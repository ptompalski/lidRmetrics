# Phase 1 Windows benchmarks

Measured on 2026-12-12 against an installed build of
`aa9f66f957f99b4e938ff874e52936d79e6f3452`. The candidate was the Phase 1
`dev` checkout based on `321148a`, including the Phase 0 work. Both packages
reported version 0.1.5.

Both runs used the same Windows x64 machine (build 26300), Intel Core
i5-13600K (14 physical cores, 20 logical cores), R 4.6.1 ucrt, and installed
dependencies. The candidate was built with Rtools45, GCC 14.3.0, and Rcpp
1.1.2. The main benchmark dependencies were lidR 4.3.3, data.table 1.18.6.1,
dplyr 1.2.1, tidyr 1.3.2, terra 1.9-60, bench 1.1.4, and ps 1.9.3. Additional
dependency versions are in the run metadata and the [Phase 0 report](BASELINE.md).

The sequential runs used `Rscript --vanilla benchmarks/benchmark.R full`
with five elapsed trials per case after parity preflight. lidR and data.table
each used one thread. The driver used fixed inputs and settings from the
[benchmark instructions](README.md). Vector cases in the table used 2,000
points. The synthetic raster used 8,000 points, Megaplot used 81,590 points,
and the four-tile catalog used 32,000 points. Pixel resolution was 20 m.

| Workload | Baseline median (ms) | Phase 1 median (ms) | Speedup | Baseline R allocation (MB) | Phase 1 R allocation (MB) |
| --- | ---: | ---: | ---: | ---: | ---: |
| Vector basic | 0.213 | 0.0201 | 10.6× | 0.0642 | 0 recorded |
| Vector HOME | 7.24 | 0.188 | 38.5× | 0.239 | 0 recorded |
| Vector voxels, 1 m | 110 | 0.809 | 136× | 17.3 | 0.155 |
| Vector voxels, 0.5 m | 233 | 1.15 | 202× | 104 | 0.167 |
| Vector voxels, 0.25 m | 1,584 | 1.11 | 1,422× | 679 | 0.182 |
| Vector set 3 | 133 | 16.8 | 7.92× | 18.9 | 1.45 |
| Synthetic pixel set 3 | 1,014 | 376 | 2.70× | 73.3 | 7.89 |
| Megaplot pixel set 3 | 17,290 | 3,401 | 5.08× | 1,433 | 120 |
| Synthetic catalog set 2 | 3,359 | 3,422 | 0.98× | 26.2 | 25.1 |

Speedups use unrounded medians. The 0.25 m baseline had a 640 ms timing IQR
and the Phase 1 run had a 0.349 ms IQR. The catalog comparison includes I/O
and output writing. Its timing IQR was 480 ms on the baseline and 288 ms
on Phase 1. The [paired results](phase1-windows.csv) include all 38 cases
with timing spread, garbage collections and numerical differences.

R allocations are decimal MB from one profiled invocation using
`bench::mark()`. The R allocation column excludes native allocations.
A separate fresh process ran the 0.25 m voxel case with `--peak-only` for
each package. Peak working set was 614 MiB on the baseline and 440 MiB on
Phase 1, a 28.3% reduction. Both peaks include package loading and input setup.

## Numerical agreement

All 38 cases passed the schema, counts, special values, and warning checks
against the pinned R source. The baseline had zero numerical differences.
The largest Phase 1 absolute difference was `5.684341886e-14` in a Megaplot
pixel result. The largest relative difference was `4.327247258e-16` in
vector set 3 with `zmin = 0`. All finite values met the comparison
tolerance of `1e-10 + 1e-8 * abs(reference)`.

Local raw trials and metadata are in `results/full-75144e322319/` (baseline)
and `results/full-7aec72901dec/` (Phase 1). The isolated peak metadata are
in `results/peak-full-103ac62fa5c9f/` and `results/peak-full-163c188bf4e/`
in the same order.
