# Phase 6 Windows texture benchmarks

The timing baseline is lidRmetrics 0.1.5 at `6635fa6`. The candidate is
the Phase 6 working tree on the same commit. Runs used Windows 11 x64
(build 26300), an Intel Core i5-13600K, R 4.6.1 ucrt, GCC 14.3.0,
Rcpp 1.1.2, lidR 4.3.3, rlas 1.10.1, terra 1.9-60, ForestTools 1.0.3,
GLCMTextures 0.6.3 and bench 1.1.4. lidR and data.table each used one
thread.

Run `Rscript --vanilla benchmarks/texture-profile.R` for each installed
build. Synthetic plots are 20 m square and generated with seed 8101.
The profiler measures LAS construction, the lidR canopy with and without
interpolation, missing-cell replacement, ForestTools GLCM, and the installed
texture wrapper separately. Stage times include their own setup and are
independent medians. The Megaplot test uses the preloaded 81,590-point
cloud distributed with lidR at a `pixel_metrics()` resolution of 20 m.
Each workload uses default texture arguments except CHM resolution.
After a warmup, each stage and vector wrapper is measured 15 times and
each raster workload five times, including runs with garbage collection.
`bench::mark()` records R bytes allocated in one profiled call.
[Paired timings and R allocations](phase6-profile-windows.csv)

## Baseline profile

| Points | CHM resolution (m) | Empty cells before interpolation | LAS (ms) | Canopy without interpolation (ms) | Canopy with interpolation (ms) | ForestTools GLCM (ms) |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 2,000 | 1 | 5 / 400 | 0.68 | 10.66 | 12.64 | 2.35 |
| 40,000 | 1 | 0 / 400 | 2.35 | 8.84 | 17.54 | 2.47 |
| 2,000 | 0.25 | 4,681 / 6,400 | 0.72 | 9.13 | 26.72 | 4.04 |
| 40,000 | 0.25 | 16 / 6,400 | 2.54 | 9.58 | 17.53 | 2.86 |

Canopy generation was the largest stage on all four synthetic workloads.
Even with all 400 canopy cells occupied, the default lidR call constructs
the raster and enters the interpolation workflow.

## End-to-end texture timing

| Workload | Phase 5B median / IQR (ms) | Phase 6 median / IQR (ms) | R allocation, Phase 5B / 6 (MB) |
| --- | ---: | ---: | ---: |
| 2,000 points, 1 m CHM | 18.88 / 0.76 | 15.80 / 4.11 | 0.900 / 0.743 |
| 40,000 points, 1 m CHM | 26.48 / 8.63 | 0.49 / 0.05 | 5.456 / 0.013 |
| 2,000 points, 0.25 m CHM | 41.76 / 17.02 | 30.53 / 5.93 | 5.716 / 4.840 |
| 40,000 points, 0.25 m CHM | 28.85 / 8.11 | 22.27 / 7.55 | 9.111 / 8.234 |
| Megaplot, 1 m CHM | 3,724.99 / 175.37 | 2,554.48 / 85.47 | 119.893 / 96.420 |
| Megaplot, 0.25 m CHM | 5,708.66 / 571.04 | 4,793.48 / 372.48 | 791.534 / 672.525 |

The 40,000-point, 1 m workload qualified for native canopy generation.
All three vector workloads with gaps retained lidR's interpolation. The
native GLCM path operates on the rounded canopy values and avoids the
raster rewrites and intermediate matrices in the default texture call.

## Peak working set

The `--peak-only` runs use Windows PeakWorkingSetSize via ps 1.9.3.
Each number comes from a fresh R process and includes package loading,
input preparation and one texture call. There were three runs per case
and build. Build order was reversed on the second pair.

| Workload | Phase 5B median (min–max), MiB | Phase 6 median (min–max), MiB |
| --- | ---: | ---: |
| 40,000 points, 1 m CHM | 660.16 (654.35–661.66) | 655.66 (655.22–662.67) |
| Megaplot, 1 m CHM | 818.57 (818.39–820.95) | 715.86 (715.77–716.83) |

The dense vector ranges overlapped. The Megaplot median fell by 102.71 MiB
in the isolated runs. [Peak working-set trials](phase6-peak-windows.csv)

## Implementation and parity

For default calls with terra output, the native GLCM path is enabled for
ForestTools 1.0.3 with GLCMTextures 0.6.3. R generates the same 32 grey
levels with left-closed bins and includes the maximum in the highest bin.
The C++ kernel counts symmetric vertical pairs and computes the same eight
metrics. It preserves the result schema and constant-image correlation
behavior. [GLCMTextures reference manual](https://ailich.r-universe.dev/GLCMTextures/doc/manual.html)

With lidR 4.3.3, the native canopy path also handles fully occupied grids of
at least two rows and two columns when the resolution is a supported
power of two and the XYZ vectors and grid extent can be represented safely.
It uses the aligned lidR grid and applies `zmin` to the original heights
before assigning cell maxima. R rounds to three decimal places as lidR
does. Gaps use lidR's `p2r(na.fill = knnidw())` and any remaining missing
values become zero. Custom canopy algorithms and explicit ForestTools
arguments use the original lidR and ForestTools workflow. The tested
fallbacks include angle lists, alternative grey-level counts, segmented
GLCM, explicit discretization limits and invalid options.

The six profile workloads passed parity. The largest absolute difference
was `1.85e-13`, observed on the fine Megaplot raster. The independent
reference requires exact names, types, order and special values, and uses
`1e-10 + 1e-8 * abs(reference)` for finite non-count values. A separate
run with seed 6106 passed 240 public outcomes and 400 default GLCM comparisons,
with maximum absolute differences of `1.28e-13` and `4.12e-13` respectively.
The candidate also passed all 72 workloads in
`Rscript --vanilla benchmarks/benchmark.R full`. Its largest absolute
difference was `3.53e-13` across the vector, raster and catalog workloads.
The two Megaplot texture medians in that run were 2.59 and 4.36 s.

The Windows source package check passed 2,219 expectations, examples
and vignette checks with zero errors, zero warnings and four existing
notes. Hosted CI and minimum-R verification are pending.

The baseline and candidate profiles are in the local
`benchmarks/results/texture-profile-a62c3e88382c/` and
`benchmarks/results/texture-profile-c28755e6ad7/` directories. The full
candidate run is in `benchmarks/results/full-1b3463da1b67/`.
