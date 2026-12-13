# Phase 5A Windows benchmarks

Measured on 2026-12-12 with lidRmetrics 0.1.5. The timing baseline
was Phase 4 at `f1ac1a8`, and the candidate was the Phase 5A working
tree on that commit. The benchmark reference used the pinned R source
at `aa9f66f957f99b4e938ff874e52936d79e6f3452` and checked echo2 counts
by actual return number.

Both builds used Windows 11 x64 (build 26300), an Intel Core i5-13600K
(14 physical and 20 logical cores), R 4.6.1 ucrt, GCC 14.3.0 from Rtools45
and Rcpp 1.1.2. The comparison used lidR 4.3.3, rlas 1.10.1, geometry 0.5.2,
terra 1.9-60 and bench 1.1.4. The runs used UTC, one lidR thread, one
data.table thread, and sequential catalog processing.

Both builds ran `Rscript --vanilla benchmarks/benchmark.R full` with
five timed repetitions after parity preflight. Vector rumple used
synthetic 20 m plots at 5 and 100 points/m². Raster calls used 20 m
pixels on a preloaded synthetic cloud at 5 points/m² or the 81,590-point
`Megaplot.laz` distributed with lidR. Tested rumple subcells were
1 m and 0.25 m. Set 3 used its default 1 m voxels. Workload seeds and
commands are in the [benchmark instructions](README.md).

`bench::mark()` measured R allocations in one profiled call and kept
trials with garbage collection. Fresh `--peak-only` processes measured
Windows peak working set via ps 1.9.3. These peaks include process
setup, loaded libraries, data preparation and one candidate call.

## Scoring path

The selector computes the lidR-aligned grid from the retained bounds,
then visits the points once to find maximum-height indices. It uses an
array when the grid has at most as many cells as input points and a hash
table keyed by occupied cell otherwise. Equal-height ties keep the first
point in a cell. Selected points reach the scorer in their original order.

The R wrapper still calls the public numeric `lidR::rumple_index()`
method. It invokes the existing Qhull triangulation with `QbB` and the
existing triangle-area code, preserving connectivity, summation and
scoring diagnostics. The original LAS path handles older lidR versions
and inputs outside the native selector's supported cases.
[lidR numeric rumple method](https://rdrr.io/cran/lidR/src/R/metrics_stdmetrics.R)

## Paired timings

| Workload | Subcell (m) | Phase 4 median / IQR (ms) | Phase 5A median / IQR (ms) | Speedup | R allocation, Phase 4 / 5A (MB) |
| --- | ---: | ---: | ---: | ---: | ---: |
| Vector rumple, 2,000 points | 1 | 4.565 / 0.131 | 2.334 / 0.010 | 1.96× | 0.443 / 0.195 |
| Vector rumple, 2,000 points | 0.25 | 9.385 / 0.139 | 7.545 / 0.112 | 1.24× | 1.084 / 0.836 |
| Vector rumple, 40,000 points | 1 | 7.116 / 0.528 | 2.579 / 0.078 | 2.76× | 2.726 / 0.197 |
| Vector rumple, 40,000 points | 0.25 | 33.420 / 0.452 | 29.776 / 0.824 | 1.12× | 5.684 / 3.156 |
| Vector set 3, 2,000 points | 1 | 6.289 / 0.388 | 3.872 / 0.647 | 1.62× | 0.808 / 0.559 |
| Vector set 3, 2,000 points | 0.25 | 10.555 / 0.360 | 8.517 / 0.120 | 1.24× | 1.448 / 1.200 |
| Vector set 3, 40,000 points | 1 | 19.292 / 0.613 | 14.373 / 0.294 | 1.34× | 5.928 / 3.399 |
| Vector set 3, 40,000 points | 0.25 | 43.351 / 1.606 | 38.401 / 1.267 | 1.13× | 8.886 / 6.358 |
| Synthetic raster rumple | 1 | 29.076 / 0.088 | 20.433 / 0.216 | 1.42× | 3.185 / 2.192 |
| Synthetic raster rumple | 0.25 | 46.443 / 1.018 | 39.627 / 1.492 | 1.17× | 5.738 / 4.744 |
| Synthetic raster set 3 | 1 | 159.776 / 9.652 | 155.363 / 2.086 | 1.03× | 5.350 / 4.357 |
| Synthetic raster set 3 | 0.25 | 183.254 / 10.598 | 172.903 / 1.300 | 1.06× | 7.903 / 6.910 |
| Megaplot raster rumple | 1 | 747.584 / 3.778 | 371.708 / 4.294 | 2.01× | 56.360 / 31.440 |
| Megaplot raster rumple | 0.25 | 770.687 / 4.102 | 507.879 / 88.214 | 1.52× | 72.904 / 47.983 |
| Megaplot raster set 3 | 1 | 1083.686 / 3.321 | 726.461 / 17.569 | 1.49× | 91.926 / 67.005 |
| Megaplot raster set 3 | 0.25 | 1091.168 / 44.471 | 771.406 / 7.703 | 1.41× | 108.470 / 83.549 |

The 1 m Megaplot set 3 median fell by 357 ms after replacing the
rumple selector. The 4.4 ms decrease for the 1 m synthetic set 3
raster was smaller than the Phase 4 IQR. The
[paired CSV](phase5a-windows.csv) contains all 60 workloads.

## Stage profile

`Rscript --vanilla benchmarks/rumple-profile.R` checked selected XYZ
coordinates and exact scores, then measured each stage in 15 timed
repetitions after warmup. Values below are median milliseconds from
independent measurements. The [profile CSV](phase5a-profile-windows.csv)
also records IQRs, ranges and R allocations.

| Input points | Subcell (m) | Selected points | LAS construction | lidR decimation | C++ selection | XYZ matrix | XY triangulation | Triangle areas and sums | Numeric scorer | Phase 5A wrapper |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 2,000 | 1 | 395 | 0.682 | 0.985 | 0.018 | 0.018 | 1.408 | 0.636 | 2.188 | 2.373 |
| 40,000 | 1 | 400 | 2.261 | 1.551 | 0.238 | 0.017 | 1.448 | 0.562 | 2.176 | 2.660 |
| 2,000 | 0.25 | 1,719 | 0.653 | 1.031 | 0.113 | 0.019 | 4.041 | 2.404 | 6.628 | 6.741 |
| 40,000 | 0.25 | 6,384 | 2.291 | 1.915 | 0.643 | 0.024 | 16.447 | 9.330 | 26.428 | 26.880 |

At 40,000 points with 0.25 m subcells, the numeric scorer took 26.4 ms
of a wrapper median of 26.9 ms. Triangulation was the largest stage,
and the XYZ matrix took 0.024 ms. The shared numeric scorer was retained
to preserve its behavior on ties and degenerate triangulations.

## Process memory

The single isolated 40,000-point vector run at 1 m measured 448.52 MiB
on Phase 4 and 445.85 MiB on Phase 5A. On the 0.25 m Megaplot raster,
three fresh processes per build gave a median of 498.41 MiB for Phase 4
(497.83–498.84) and 506.86 MiB for Phase 5A (506.60–508.90).
The raster's peak working set increased by 8.45 MiB despite 24.92 MB
less R allocation per profiled call. The source of the peak increase
was undetermined.

## Numerical agreement

All 60 workloads passed against the pinned reference on both builds.
Standalone rumple had zero observed differences. The largest absolute
deviation across all metrics was `3.526345882e-13` in the synthetic
50 m set 3 raster. The largest relative deviation was `1.048168748e-10`
in the Megaplot set 1 and 2 rasters. Both deviations also occurred on
Phase 4. Counts, names, types, special values, raster geometry and
preflight warnings matched.

Local raw trials and metadata are in `results/full-130241fba7350/`
(Phase 4), `results/full-cb3c5b526419/` (Phase 5A) and
`results/rumple-profile-55ec6cbe6190/`. The vector peak runs are in
`results/peak-full-1229858ea3342/` and `results/peak-full-c5fc72053d5b/`.
The raster peak runs, in order, are under `results/` with the following
names.

| Build | Run |
| --- | --- |
| Phase 4 | `peak-full-11cd855376061` |
| Phase 5A | `peak-full-118b42c357cd1` |
| Phase 5A | `peak-full-f6a86cb72e56` |
| Phase 4 | `peak-full-ee07ba62b8f` |
| Phase 4 | `peak-full-f8885bbb59` |
| Phase 5A | `peak-full-c59025d9605c` |
