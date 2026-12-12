# Phase 5B Windows benchmarks

The timing baseline is the package at `c2e7297`, whose package source
matches Phase 5A at `26b4711`. The candidate is the Phase 5B working tree
on `c2e7297`. Both are lidRmetrics 0.1.5. Before timing each case, the driver
compared outputs with the pinned R implementation at
`aa9f66f957f99b4e938ff874e52936d79e6f3452`, with independent counts for the
approved echo2 return-label correction.

Runs on 2026-12-12 used Windows 11 x64 (build 26300), an Intel Core
i5-13600K (14 physical and 20 logical cores), R 4.6.1 ucrt, GCC 14.3.0
from Rtools45, Rcpp 1.1.2, lidR 4.3.3, rlas 1.10.1, geometry 0.5.2,
terra 1.9-60 and bench 1.1.4. They used UTC, one lidR thread, one data.table
thread and sequential catalog processing.

Both builds ran `Rscript --vanilla benchmarks/benchmark.R full`. Each
timing uses five trials after parity preflight, including trials with
garbage collection. Vector cases use seeded 20 m plots. Set 3 raster
cases use preloaded synthetic clouds and the 81,590-point `Megaplot.laz`
distributed with lidR. Catalog cases process four synthetic LAZ tiles
with 40 m chunks, use 20 m raster cells and write 64-bit GeoTIFFs. LAZ
generation is setup, and the OS disk cache is warm. Tested synthetic set 3
densities ranged from 1 to 100 points/m². The separate KDE profile uses
50 trials on 2,000 and 40,000 points at bandwidth 2, with and without a
2 m height cutoff. [Benchmark commands and workload details](README.md)

`bench::mark()` records R allocations in one profiled invocation. Native
allocations are outside that count. Candidate-only `--peak-only` runs
measure Windows peak working set via ps 1.9.3 in a fresh process. These
peaks include package loading, input preparation and one metric call.

## Implementation and parity

The integrated set reuses the set 2 height and return kernels. It sorts
the retained heights with their input positions for use by the height
statistics and HOME. Tied heights retain input order during HOME's
ascending and descending sums. KDE receives the retained heights in
input order and continues to call `stats::density()`. Peak reporting uses
the same peak detection, strength and elevation ordering. The legacy KDE
reporting path handles unusual peak counts, non-vector inputs and curves
with no detected peaks.

Rumple scores the full cloud through the Phase 5A selector and lidR's
numeric method. Voxels use the cutoff after height rounding. The set 2
components, KDE and HOME use the cutoff on original heights. Inputs
outside the shared height and return path use the standalone wrapper
composition. HOME uses the R fallback when cumulative sums or intensities
are outside the native path. The rumple and voxel wrappers keep their
existing fallbacks.

An additional 400 seeded KDE calls matched Phase 5A exactly, including
options, warnings and errors. Another 200 seeded set 3 calls had zero
observed numerical differences and matched warnings and errors. Windows
`R CMD check --no-manual` ran 2,144 passing expectations, examples and
vignette checks with zero errors, zero warnings and four existing notes.

## KDE stage profile

| Points | Cutoff (m) | Phase 5A wrapper median / IQR (ms) | Phase 5B wrapper median / IQR (ms) | Density median, Phase 5A / 5B (ms) |
| ---: | ---: | ---: | ---: | ---: |
| 2,000 | NA | 0.518 / 0.042 | 0.332 / 0.028 | 0.219 / 0.219 |
| 40,000 | NA | 0.940 / 0.085 | 0.792 / 0.095 | 0.584 / 0.562 |
| 2,000 | 2 | 0.465 / 0.027 | 0.307 / 0.029 | 0.205 / 0.209 |
| 40,000 | 2 | 0.922 / 0.130 | 0.768 / 0.122 | 0.494 / 0.477 |

The peak scan took 11–13 µs across the paired profiles. The profiler
recorded the same R allocation for each wrapper workload in both builds.
The five-trial full suite had mixed standalone KDE timing at high density.
[KDE stage data](phase5b-kde-windows.csv)

## Full benchmark

All 69 cases passed parity for both builds, including 27 set 3 workloads.
The maximum absolute difference from the pinned reference was
`3.526345882e-13` in each build and among the set 3 workloads. The check
requires exact schema, counts, and special values and uses a tolerance of
`1e-10 + 1e-8 * abs(reference)` for finite non-count values.

| Set 3 workload | Phase 5A median / IQR (ms) | Phase 5B median / IQR (ms) | R allocation, Phase 5A / 5B (MB) |
| --- | ---: | ---: | ---: |
| Vector, 2,000 points | 5.59 / 2.45 | 7.76 / 0.83 | 0.559 / 0.567 |
| Vector, 40,000 points | 16.16 / 3.17 | 13.18 / 0.48 | 3.399 / 3.560 |
| Vector, 2,000 points, `zmin = 2` | 6.43 / 2.45 | 4.08 / 1.66 | 0.657 / 0.562 |
| Synthetic raster, 5 points/m² | 185.31 / 47.81 | 163.50 / 17.47 | 4.357 / 4.390 |
| Synthetic raster, 25 points/m² | 230.01 / 17.86 | 207.30 / 15.91 | 11.345 / 11.507 |
| Megaplot raster | 751.27 / 19.73 | 724.16 / 64.40 | 67.012 / 67.381 |
| Catalog, 5 points/m², 1 m voxels | 1,717.93 / 37.05 | 1,890.45 / 72.77 | 27.312 / 27.465 |
| Catalog, 5 points/m², 0.5 m voxels | 1,628.30 / 57.09 | 1,556.88 / 308.72 | 27.675 / 27.827 |
| Catalog, 25 points/m², 1 m voxels | 1,978.03 / 37.08 | 2,024.07 / 106.14 | 71.066 / 71.783 |

The retained order adds a small allocation to unfiltered set 3 calls.
At 40,000 points, R allocation rose by about 160 kB. With a 2 m cutoff on
the 2,000-point vector, sharing the retained heights and avoiding separate
return-vector filtering reduced R allocation by about 95 kB.
[All timings and numerical differences](phase5b-windows.csv)

## Focused timing repeats

Four fresh processes per workload repeated parity preflight and five timed
trials. The first pair ran Phase 5B then Phase 5A. The second pair reversed
that order. All 16 runs passed parity.

| Set 3 workload | Phase 5A pair 1 / pair 2 median (ms) | Phase 5B pair 1 / pair 2 median (ms) |
| --- | ---: | ---: |
| Vector, 2,000 points | 4.14 / 3.89 | 3.54 / 3.72 |
| Vector, 40,000 points | 13.93 / 13.58 | 11.78 / 11.50 |
| Megaplot raster | 771.23 / 703.13 | 719.35 / 700.12 |
| Catalog, 5 points/m², 1 m voxels | 1,825.09 / 1,705.30 | 1,709.94 / 1,728.11 |

The 2,000-point slowdown in the full run did not recur. At 40,000
points the focused medians fell by about 15% in both pairs. The Megaplot
median improved by 52 ms in the first pair and 3 ms in the second.
The catalog median changed direction between pairs, with overlapping
trial ranges in both. The repeat runs show no consistent catalog timing change.

## Peak working set

Each cell shows the median and min–max range across three fresh processes.
The runs reversed build order for the second pair.

| Set 3 workload | Phase 5A, MiB | Phase 5B, MiB |
| --- | ---: | ---: |
| Vector, 40,000 points | 456.32 (456.19–456.65) | 455.17 (455.12–456.00) |
| Megaplot raster | 492.17 (491.02–493.11) | 493.30 (493.11–493.30) |
| Catalog, 0.5 m voxels | 759.20 (754.03–762.93) | 758.75 (755.54–761.54) |

Median peaks differed by about 1.2 MiB or less on these workloads.

The full runs are recorded under `benchmarks/results/full-11e8c611f6f57/`
and `benchmarks/results/full-133006187398d/`. The paired KDE profiles are in
`benchmarks/results/kde-profile-134087d325178/` and
`benchmarks/results/kde-profile-128b841df4a8b/`. The local
`phase5b-*-focused-*.log` and `phase5b-*-peak-*.log` files identify the
individual runs and trial data.
