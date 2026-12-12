# Rumple area accumulator prototype

Measured on 2026-12-12 using Phase 5A at `26b4711` as the baseline.
Both paths ran with lidRmetrics 0.1.5, R 4.6.1 ucrt, Rcpp 1.1.2, lidR
4.3.3, geometry 0.5.2, terra 1.9-60 and bench 1.1.4 on Windows 11 x64
(build 26300), an Intel Core i5-13600K and GCC 14.3.0 from Rtools45. The
runs used UTC, one lidR thread and one data.table thread.

The experiment compiles the benchmark-only C++ file with `Rcpp::sourceCpp()`.
The reference calls lidR's `C_tinfo()` and sums the 3D and projected area
columns. The prototype computes the same cross products and accumulates
both areas directly in triangle order. It uses extended accumulators
where the compiler provides them and casts each sum to double before
division, as R's `sum()` does. Both use the original Qhull triangle
indices and `QbB` options. [lidR triangle information source](https://github.com/r-lidar/lidR/blob/master/src/C_delaunay.cpp)

Run `Rscript --vanilla benchmarks/rumple-area.R` from the repository root
with an installed Phase 5A package. The area-stage comparison uses
precomputed triangles. The vector and raster comparisons run the two
area routines in the same benchmark wrapper, including selection and
triangulation. The harness checks the wrapper reference against the
installed public metric before timing. Vectors used synthetic 20 m
plots from seed 8101, with 2,000 or 40,000 points. Raster calls used the
preloaded 81,590-point `Megaplot.laz` at 20 m pixel resolution. Both
levels used 1 m and 0.25 m rumple subcells.

Each comparison used two blocks per implementation with reversed order
and a warmup before each block. Each implementation ran 30 area-stage,
20 full vector, or 10 raster repetitions per workload. Timings include
garbage collection when it occurs. R allocations come from `bench::mark()`
and report the median of the two profiled calls.

## Results

| Workload | Subcell (m) | Phase 5A median / IQR (ms) | Prototype median / IQR (ms) | Speedup | R allocation, Phase 5A / prototype (MB) |
| --- | ---: | ---: | ---: | ---: | ---: |
| Area stage, 40,000 input points | 1 | 0.678 / 0.359 | 0.0029 / 0.0004 | 234× | 0.063 / 0 recorded |
| Area stage, 40,000 input points | 0.25 | 10.442 / 3.643 | 0.0337 / 0.0009 | 310× | 1.020 / 0 recorded |
| Full vector, 40,000 points | 1 | 2.748 / 0.349 | 1.978 / 0.286 | 1.39× | 0.197 / 0.134 |
| Full vector, 40,000 points | 0.25 | 29.902 / 2.485 | 18.817 / 5.943 | 1.59× | 3.156 / 2.136 |
| Megaplot raster | 1 | 350.273 / 32.362 | 270.462 / 24.506 | 1.30× | 31.435 / 24.500 |
| Megaplot raster | 0.25 | 499.486 / 32.278 | 335.806 / 31.092 | 1.49× | 47.979 / 35.545 |

The 2,000-point vector median at 1 m increased from 2.38 to 2.71 ms in
the reported run. The trial ranges overlapped and the first run's median
decreased from 2.69 to 1.77 ms. The Megaplot medians improved at both
subcell sizes in both runs. The [paired CSV](rumple-area-windows.csv)
contains the full reported timings, spread and R allocations.

The hand-computed score and degenerate mesh checks passed. The direct
comparison gave zero observed differences on both diagonals of a
cocircular square, a nearly collinear facet, 200 seeded meshes, all
four synthetic workloads, and both Megaplot rasters. Qhull warned about
missing points on the 100 seeded meshes with a large projected offset.
Each area routine was evaluated on the same triangulated subset. The
Megaplot parity checks included matching raster geometry, missing values
and warnings. The collinear wrapper case reproduced `NA_real_`.

Local output and metadata for the reported run are in
`results/rumple-area-5d1812696346/`. The first timing run is in
`results/rumple-area-3aa0579d6ffb/`.
