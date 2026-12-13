# Phase 8 Windows performance verification

The timing baseline is `aa55621`, the locally checked Phase 7 build. The
candidate is the Phase 8 working tree from that commit. Both builds are
lidRmetrics 0.1.5. The benchmark driver checks each build against the
pinned R implementation at `aa9f66f957f99b4e938ff874e52936d79e6f3452`, with
independent counts for the approved echo2 return-label correction.

Runs on 2026-12-13 used Windows 11 x64 (build 26300), an Intel Core i5-13600K
(14 physical and 20 logical cores), R 4.6.1 ucrt, and Rtools45 GCC 14.3.0.
The installed dependencies included lidR 4.3.3, Rcpp 1.1.2, geometry 0.5.2,
ForestTools 1.0.3, GLCMTextures 0.6.3, rlas 1.10.1, terra 1.9-60 and bench
1.1.4. Full and warm profile runs used one lidR and one data.table thread,
with the full driver using sequential LAScatalog processing.

## Decisions from profiling

- Rumple uses the existing Qhull options and triangle order. The native
  scorer accumulates the 3D and XY areas directly, avoiding the per-triangle
  information matrix. The reproduced prototype had zero observed
  difference across 200 seeded meshes and on both Megaplot grids. The
  reference and prototype Megaplot medians were 348.09 and 298.80 ms with
  1 m subcells and 531.81 and 409.57 ms with 0.25 m subcells. The integrated
  fine-subcell profile on 40,000 points measured 18.08 ms in Qhull and
  0.040 ms in area accumulation. Reusing Qhull retains its triangle choices
  and diagnostics. [Prototype method](RUMPLE-AREA.md)
- Default texture now initializes the supported backend on the first call.
  Eligible gapped grids use native maxima, the original buffered convex hull
  and lidR's KNN-IDW on occupied cell centres in raster order. The code uses
  lidR's three-decimal rounding and fills remaining missing cells with zero.
  The fast canopy path requires lidR 4.3.3 and a supported power-of-two
  resolution. The existing interpolation path also handles degenerate hulls
  and verbose or debug runs. Custom rasterizers and explicit GLCM options
  use the existing lidR and ForestTools workflow.
- The paired KDE profile measured 14–24 µs for the peak scan at fine subcell
  sizes, compared with 0.213–0.687 ms for the full density estimator. The current R
  estimator already uses compiled binning and FFT. The phase retains it and
  its option handling. Profile stages are measured separately and their
  medians are independent.
- Voxel histogram counting reuses the C++ counter with the same right-closed
  bins and boundary tolerance. R still generates the regular axes, and lidR
  still rounds the XYZ coordinates. The sparse kernel still counts occupied
  coordinates outside the regular axes. The canopy density, LAD and
  dispersion break callbacks are small relative to the measured workflows.
  Their sequence behavior remains delegated to R.

The warm profile uses 30 trials on seeded 20 m plots with 2,000 and 40,000
points and 1 m and 0.25 m cells. The warm 2,000-point texture median fell
from 14.62 to 2.51 ms at 1 m and from 28.11 to 12.07 ms at 0.25 m. With the
fine grid and 40,000 points, the old voxel histogram alone took 1.40 ms and
the complete voxel call fell from 7.97 to 6.93 ms. On the same grid the set
3 median fell from 44.11 to 36.11 ms. Sequence callbacks took 8–22 µs for
canopy density, dispersion and LAD. The 1 m, 40,000-point profile had more
timing variation between runs, including stages shared by both builds.
[Warm stage timings and allocations](phase8-profile-windows.csv)

## Public R workflows

Both builds passed all 72 full benchmark preflights. The largest absolute
difference against the pinned reference was `3.526345882e-13` in each build.
Preflight requires exact names, types, order, counts, special values and
warnings. Finite non-count values use `1e-10 + 1e-8 * abs(reference)`.
Each pair used `Rscript --vanilla benchmarks/benchmark.R full`, with five
timed trials including garbage collection. Synthetic vector plots were
20 m square. The preloaded Megaplot used 81,590 points and 20 m pixels.
The catalog read four synthetic LAZ tiles using 40 m chunks and 20 m pixels,
and wrote a 64-bit GeoTIFF. LAZ generation was setup and the OS file cache
was warm. R allocations come from `bench::mark()` and exclude native
allocations. [Full timing and parity data](phase8-windows.csv)

| Workload | Baseline median / IQR (ms) | Phase 8 median / IQR (ms) | R allocation, baseline / Phase 8 (MB) |
| --- | ---: | ---: | ---: |
| Vector voxels, 2,000 points, 0.25 m | 0.664 / 0.042 | 0.492 / 0.140 | 0.182 / 0.103 |
| Vector rumple, 40,000 points, 1 m | 3.69 / 1.48 | 1.94 / 0.15 | 0.197 / 0.134 |
| Vector texture, 2,000 points, 1 m | 19.19 / 7.02 | 2.09 / 0.40 | 0.743 / 0.237 |
| Vector set 3, 40,000 points | 14.29 / 2.37 | 11.58 / 2.28 | 3.560 / 3.186 |
| Megaplot rumple, 1 m subcells | 463.90 / 86.89 | 291.45 / 10.31 | 31.440 / 24.504 |
| Megaplot rumple, 0.25 m subcells | 598.56 / 27.44 | 390.55 / 96.09 | 47.983 / 35.549 |
| Megaplot texture, 1 m CHM | 2,854.91 / 104.07 | 361.67 / 49.15 | 96.424 / 34.987 |
| Megaplot texture, 0.25 m CHM | 5,024.16 / 242.24 | 2,294.57 / 267.08 | 672.529 / 240.253 |
| Megaplot set 3, 0.25 m subcells | 915.12 / 35.13 | 684.24 / 13.90 | 83.925 / 69.051 |
| Catalog set 3, 5 points/m², 0.5 m voxels | 1,681.89 / 147.20 | 1,664.24 / 119.85 | 27.829 / 25.366 |
| Catalog set 3, 25 points/m², 1 m voxels | 1,857.08 / 159.71 | 1,951.44 / 52.56 | 71.785 / 67.568 |

The texture and rumple rasters had the largest elapsed-time gains. Catalog
allocations decreased, while median elapsed times varied in both directions.

## Fresh R processes

The cold texture measurements start after loading lidRmetrics and preparing
the vectors. lidR, ForestTools and GLCMTextures start unloaded. The timings
include their initialization, which accounts for much of the total.
There were three fresh processes per workload and build, with the build
order reversed in the second pair. The parity comparison ran after each
timed call. Cold dense texture on 40,000 points at 1 m went from a median of
3.11 s (3.08–3.14) to 2.93 s (2.92–2.94). Cold gapped texture on 2,000
points at 0.25 m went from 3.11 s (3.08–3.14) to 3.00 s (2.98–3.03).
All twelve cold runs passed parity.

Peak working set uses Windows `PeakWorkingSetSize` via ps 1.9.3. Three
fresh `--peak-only` runs per workload and build include package loading,
setup and one public call. The second pair reversed build order. Units are
MiB. [Individual cold and peak trials](phase8-isolated-windows.csv)

| Workload | Baseline median (min–max) | Phase 8 median (min–max) |
| --- | ---: | ---: |
| Set 3 vector, 40,000 points | 454.96 (454.58–455.29) | 454.55 (454.47–454.96) |
| Megaplot texture, 0.25 m CHM | 721.50 (720.45–721.86) | 687.36 (686.86–688.90) |
| Catalog set 3, 0.5 m voxels | 757.85 (757.40–758.69) | 753.85 (752.01–756.84) |

## Verification

- `R CMD build` and `R CMD check --no-manual` passed on Windows with 2,304
  testthat expectations, all examples and the vignette. There were zero
  errors, zero warnings and two notes for the top-level GPL license file
  and calls into lidR internals. The latter now lists the version-gated
  `interpolate_knnidw()` call.
- All 20 frozen R fixtures matched their pinned Git blobs. All 39 R and
  C++ source files in the Phase 7 baseline snapshot matched `aa55621`.
  Separate installed-build comparisons using seed 8108 matched warnings,
  messages and results on 180 cases each for texture, rumple and voxels.
  The rumple and voxel values matched exactly. The largest absolute
  texture difference was `1.421085e-14`.
- `benchmarks/phase8-kernels.cpp` passed when compiled without R or Rcpp.
  Run the following from the repository root with a C++17 toolchain.

  ```sh
  mkdir -p benchmarks/results
  g++ -std=c++17 -O2 -Wall -Wextra -pedantic -Isrc benchmarks/phase8-kernels.cpp \
    src/rumple.cpp src/texture.cpp src/voxels.cpp src/vertical_profile.cpp \
    -o benchmarks/results/phase8-kernels
  benchmarks/results/phase8-kernels
  ```

Hosted CI and verification on the declared minimum R version remain
pending. The local raw full runs are in
`benchmarks/results/full-106c02b8e6fd5/` and
`benchmarks/results/full-e004aa7709e/`. The warm stage profiles are in
`benchmarks/results/phase8-profile-f52c28f6ace/` and
`benchmarks/results/phase8-profile-577019846502/`. The local package check is
in `benchmarks/results/phase8-check/lidRmetrics.Rcheck/`.
