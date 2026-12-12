# Phase 0 Windows baseline

Measured 2026-12-12 using the installed package from
`aa9f66f957f99b4e938ff874e52936d79e6f3452` (lidRmetrics 0.1.5). The executable
reference came from the same commit and ran with the same dependencies as
the installed package. The timings establish the current implementation's
baseline.

The machine ran Windows 11 x64 (build 26300) with an Intel Core i5-13600K
(14 physical cores, 20 logical cores) and R 4.6.1 ucrt. R was built with GCC
and GNU Fortran 14.3.0. No local C++ compiler or `make` was on PATH. The
benchmark used lidR 4.3.3, terra 1.9-60, rlas 1.10.1, data.table 1.18.6.1,
dplyr 1.2.1, tidyr 1.3.2, magrittr 2.0.5, lazyeval 0.2.3, glue 1.8.1,
Lmoments 1.3-2, geometry 0.5.2, ForestTools 1.0.3, future 1.83.0,
bench 1.1.4 and ps 1.9.3. lidR and data.table each used one thread and
future used sequential execution. R warned that the lidR and future
Windows binaries were built under R 4.6.2.

## Smoke run

Each case had three elapsed trials following parity preflight. Vector inputs
were 2,000 points (5 points/m² over 20 × 20 m). Pixel inputs were 8,000
points, rasterized at 20 m. The catalog read four LAZ tiles with 32,000
total points, using 40 m chunks, 20 m pixels and lidR's 2 m wall-to-wall
buffer, and wrote a GeoTIFF. Median and IQR are in milliseconds. R allocation
is from one profiled invocation and uses decimal megabytes.

| Workload | Median (ms) | IQR (ms) | R allocation (MB) |
| --- | ---: | ---: | ---: |
| Vector basic | 0.167 | 0.057 | 0.064 |
| Vector HOME | 3.10 | 0.286 | 0.239 |
| Vector voxels, 1 m | 49.5 | 2.92 | 17.3 |
| Vector set 1 | 1.85 | 1.17 | 0.440 |
| Vector set 2 | 2.49 | 0.289 | 0.708 |
| Vector set 3 | 57.4 | 0.921 | 18.9 |
| Pixel set 2 | 113 | 2.77 | 4.72 |
| Pixel set 3 | 409 | 9.94 | 73.3 |
| Catalog set 2 | 1,236 | 20.6 | 26.3 |

All nine cases passed schema, warning and value parity. The worst absolute
and relative differences were both zero. The Windows process peak working
set was 971,268,096 bytes (926 MiB), including setup and the reference
preflight. That process-wide value and the per-case R allocation column
measure different aspects of memory use.

## Full run

All 38 cases passed with zero absolute and relative numerical differences
across the preflight comparisons. The five trials per case covered every
individual metric and all three sets. The tracked [full summary](baseline-windows.csv)
includes the density, voxel-size, height cutoff, and pixel resolution
sweeps. Selected cases show the effect of voxel size on the same 2,000 points
and the pipeline times on the 81,590-point Megaplot cloud.

| Workload | Median (ms) | IQR (ms) | R allocation (MB) |
| --- | ---: | ---: | ---: |
| Vector voxels, 2 m | 30.7 | 2.10 | 3.63 |
| Vector voxels, 1 m | 46.4 | 0.708 | 17.3 |
| Vector voxels, 0.5 m | 116 | 16.8 | 104 |
| Vector voxels, 0.25 m | 820 | 201 | 679 |
| Megaplot pixel set 2 at 20 m | 451 | 8.45 | 41.6 |
| Megaplot pixel set 3 at 20 m | 7,214 | 137 | 1,433 |
| Catalog set 2, four synthetic LAZ tiles | 1,243 | 124 | 26.2 |

The full run's process peak was 1,309,474,816 bytes (1,249 MiB). A separate
`--peak-only` run of the 0.25 m voxel case peaked at 645,865,472 bytes
(616 MiB), including input setup and loaded libraries. These data support
prioritizing the sparse representation once voxel grid parity is covered.
The full run and its 190 individual trials are in the local
`results/full-d72c3cb65c4e/` directory. The smoke and isolated peak run are in
`results/smoke-117b8f9dc8a/` and `results/peak-full-c14c12b298f/`.

## Package checks

| Source | Command | Observed result |
| --- | --- | --- |
| Pinned baseline | `R CMD check --no-manual` | 1 error, 3 warnings, 3 notes. The obsolete `MaxReturnNumber` argument in the echo2 example caused the error. |
| Phase 0 | `R CMD check --no-manual --no-examples` | 0 errors, 1 warning, 4 notes. The vignette built and rebuilt. testthat 3.3.2 reported 205 passing expectations, zero failures, warnings or skips. |

The remaining check warning is the missing Rd documentation for
`KeepReturns` in the metric sets. Notes cover the title punctuation, GPL-3
license file, private namespace calls, and unresolved namespace or
data-masking bindings. Phase 0 declares existing direct uses of
`data.table`, `rlas` and the example dependency `sf`. The CI matrix is
configured for the same check with examples disabled pending the
documentation fix. Only the Windows run has been verified.
