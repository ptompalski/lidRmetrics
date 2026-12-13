# Real-tile benchmark: Ontario transects (Linux)

Paired `lidR::pixel_metrics()` timings for every public shortcut on three
1 km² normalized ALS tiles. The original R-only package
(`aa9f66f`, lidRmetrics 0.1.5) is compared with the current C++ build (`dev`
at `23385c1`). The tiles are local, restricted data and are not tracked.

## Method

- Ubuntu 26.04.1, Intel Xeon Gold 5218 (64 logical CPUs, shared host),
  R 4.6.1, GCC 15.2.0, lidR 4.3.4, data.table 1.18.6.1, terra 1.9.60,
  sf 1.1.4, geometry 0.5.2, Lmoments 1.3.2, ForestTools 1.0.3, GLCMTextures 0.6.3.
- Each build in a separate isolated library and process, with one lidR and one
  data.table thread. Up to 10 jobs ran concurrently on the 64-CPU host, which
  had a load of about 6 from other work. Timings include contention.
- `readLAS(select = "xyzirnc", filter = "-drop_class 7 18 -drop_withheld")`,
  then `pixel_metrics(las, .metrics_<name>, res = 20)`. Reading is not timed.
  `null` is `~list(n = length(Z))`, the lidR grouping and raster floor.
- Three repetitions, except one for the original voxels, set 3, texture,
  rumple and HOME on tiles B and C. Tables report medians.
- Texture drops points in 20 m cells with fewer than three points, identically
  for both builds. Tile A still fails in both builds (see below).
- Each raster pair was compared layer by layer.

| Tile | Points | Density (pts/m²) | Cover |
| --- | ---: | ---: | --- |
| A `1kmZ154790576802025L` | 1,199,571 | 1.2 | Mostly flat (97% of cells all Z = 0) |
| B `1kmZ155130539102021L` | 36,491,250 | 34 | Forest, 43% low-vegetation cells |
| C `1kmZ154210560602025L` | 64,764,703 | 62 | Forest with large canopy gaps |

## Results (seconds)

"Net ×" subtracts each build's `null` time to isolate lidRmetrics work.
It is omitted when the C++ remainder is under 0.1 s.

| Function | A R | A C++ | A × | B R | B C++ | B × | B net × | C R | C C++ | C × | C net × |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| set3 | 222.6 | 8.81 | 25.3 | 341.7 | 30.42 | 11.2 | 13.3 | 397.7 | 42.57 | 9.3 | 11.5 |
| set2 | 9.5 | 3.13 | 3.0 | 32.9 | 11.23 | 2.9 | 4.5 | 52.9 | 15.81 | 3.3 | 6.3 |
| set1 | 5.7 | 2.24 | 2.6 | 25.3 | 9.90 | 2.6 | 4.1 | 42.3 | 14.60 | 2.9 | 5.8 |
| voxels | 165.0 | 0.84 | 197 | 258.6 | 11.42 | 22.6 | 39.7 | 292.5 | 20.20 | 14.5 | 24.9 |
| texture | fail | fail | — | 145.3 | 7.51 | 19.4 | 56.7 | 151.1 | 23.76 | 6.4 | 9.5 |
| rumple | 17.4 | 3.79 | 4.6 | 32.6 | 11.05 | 2.9 | 4.6 | 39.2 | 15.55 | 2.5 | 4.5 |
| HOME | 18.1 | 0.31 | 57.8 | 27.8 | 9.96 | 2.8 | 4.6 | 34.0 | 18.03 | 1.9 | 2.7 |
| kde | 2.7 | 1.77 | 1.5 | 8.3 | 7.60 | 1.1 | 1.2 | 12.8 | 11.84 | 1.1 | 1.3 |
| echo2 | 4.7 | 0.65 | 7.2 | 10.7 | 5.45 | 2.0 | 13.5 | 14.8 | 9.28 | 1.6 | 12.6 |
| lad | 1.7 | 0.48 | 3.5 | 8.2 | 6.28 | 1.3 | 2.5 | 13.3 | 11.21 | 1.2 | 1.9 |
| interval | 1.4 | 0.43 | 3.2 | 6.8 | 6.04 | 1.1 | 1.6 | 12.1 | 10.70 | 1.1 | 1.7 |
| dispersion | 0.9 | 0.42 | 2.1 | 10.0 | 8.43 | 1.2 | 1.4 | 17.1 | 15.23 | 1.1 | 1.3 |
| percentiles | 1.0 | 0.40 | 2.5 | 8.0 | 7.15 | 1.1 | 1.3 | 14.3 | 13.14 | 1.1 | 1.2 |
| Lmoments | 0.5 | 0.59 | 0.8 | 7.7 | 7.70 | 1.0 | 0.9 | 14.1 | 13.58 | 1.0 | 1.1 |
| canopydensity | 0.6 | 0.46 | 1.2 | 6.5 | 6.02 | 1.1 | 1.4 | 11.6 | 10.68 | 1.1 | 1.5 |
| echo | 0.4 | 0.35 | 1.1 | 6.5 | 5.29 | 1.2 | 5.2 | 11.8 | 9.81 | 1.2 | 2.9 |
| basic | 0.4 | 0.36 | 1.1 | 6.8 | 5.40 | 1.3 | 4.6 | 11.5 | 9.45 | 1.2 | 4.2 |
| percabove | 0.4 | 0.45 | 1.0 | 5.4 | 5.64 | 1.0 | 0.4 | 9.3 | 9.62 | 1.0 | 0.5 |
| null | 0.3 | 0.31 | — | 5.2 | 5.04 | — | — | 8.8 | 8.81 | — | — |

Parity: names and dimensions matched in all 56 compared pairs. The largest
absolute difference was 1.8e-12 (`zcv`). The only missing-value differences
were 1–2 cells of `n_return_4` in echo2, set 2 and set 3 on tiles B and C.
These reflect the approved echo2 label correction.

Texture on tile A failed in both builds with the GEOS error
`Invalid number of points in LinearRing found 2`. The legacy lidR canopy
gap-filling path raises it on cells whose points have a degenerate XY hull,
including a single point. This is pre-existing and needs a policy decision.

## Profile of remaining C++ time

`Rprof()` of one C++ run (5 ms sampling).

| Stage | B set3 (30.4 s) | C set3 (41.4 s) | Notes |
| --- | ---: | ---: | --- |
| lidR grouping and raster (`null`) | ≈5.0 | ≈8.8 | `raster_cell_from_xy`, `range`, `forderv`, sf bbox; outside lidRmetrics |
| `voxels_cpp` + `lidR:::round_any` | 6.1 + 1.4 | 8.3 + 2.9 | Tuple sort of all points; three R roundings and `seq()` callbacks per cell |
| `metric_set_cpp` | 5.5 | 9.2 | Mostly `std::sort` of heights and (height, index) pairs |
| rumple (`geometry::delaunayn`) | 5.0 | 5.1 | Qhull; scoring is already native |
| set 2 composed fallback | 2.8 | small | Native set declines when only L-moments declines |
| `stats::density()` (KDE) | 2.1 | 2.5 | Compiled binning and FFT, R-level setup |
| HOME | 1.3 | — | Uses the shared order in set 3 |

Standalone HOME on tile C spent 8.7 s in `home_cpp`, which sorts an index
vector through an indirect comparator. The shared set path sorts contiguous
pairs. Standalone texture on tile C spent 12 s in R gap filling: lidR KNN-IDW
5.0 s, sf buffer and intersection 2.3 s, `chull` 2.2 s and LAS construction.

## Follow-up optimizations (candidates 1, 2, 3 and 7)

The approved follow-up kept every output identical and changed four internals:

1. When only L-moments decline, the native set keeps its other components and
   the R wrapper fills the seven L-moment values with the existing
   `Lmoments::Lmoments()` path.
2. Voxels apply `lidR:::round_any()` (`round(x / size) * size`) in C++,
   mark occupancy on a dense key grid or sort packed 64-bit keys, and rebuild
   the `seq(by =)` axes natively. Keys beyond 2^50 use the previous tuple sort.
3. Standalone HOME sorts contiguous (height, index) pairs.
4. Assertion helpers capture the argument expression with
   `lazyeval::expr_find()` and deparse it only for the error message.

The paired rerun installed the working tree into `lib-opt` and ran it against
`lib-cpp` (`23385c1`) on the same three tiles. Each label ran three repeats,
with six jobs at a time on the shared host. All 21 raster pairs matched
exactly: same names, no missing-value mismatches and a maximum absolute
difference of 0.

| Tile | Metric | C++ `23385c1` (s) | Follow-up (s) | Speedup | Follow-up minus `null` (s) |
| --- | --- | ---: | ---: | ---: | ---: |
| A | set3 | 9.04 | 6.60 | 1.37 | 6.33 |
| A | set2 | 3.22 | 1.44 | 2.23 | 1.17 |
| A | set1 | 2.25 | 1.00 | 2.26 | 0.73 |
| A | voxels | 0.83 | 0.49 | 1.69 | 0.22 |
| B | set3 | 29.75 | 22.26 | 1.34 | 17.22 |
| B | set2 | 11.58 | 9.72 | 1.19 | 4.68 |
| B | set1 | 9.94 | 8.62 | 1.15 | 3.57 |
| B | voxels | 11.43 | 6.63 | 1.72 | 1.58 |
| B | HOME | 9.54 | 9.25 | 1.03 | 4.21 |
| C | set3 | 40.85 | 32.21 | 1.27 | 23.39 |
| C | set2 | 15.70 | 15.65 | 1.00 | 6.83 |
| C | set1 | 14.87 | 14.72 | 1.01 | 5.89 |
| C | voxels | 20.20 | 11.63 | 1.74 | 2.80 |
| C | HOME | 17.97 | 17.75 | 1.01 | 8.92 |

Rumple, HOME on tile A and `null` were unchanged within 2%. Combined with the
earlier legacy medians, set 3 is now 33.7×, 15.4× and 12.3× faster than the
original R package on tiles A, B and C. Voxels are 337×, 39× and 25× faster.
These cross-run ratios use legacy timings from the first run, which had
heavier contention.

The pair sort reduced standalone HOME by only about 0.3 s per tile, much
less than estimated. A follow-up `Rprof()` of tile C still attributed 7.7 s
to `home_cpp`. An offline C++17 microbenchmark sorted 2,573 synthetic cells
of 25,000 heights rounded to 0.01 m. `home()` took 8.27 s and the pair sort
alone 6.73 s. A stable 11-bit LSD radix sort that skips constant digits,
followed by `home_from_order()`, took 3.42 s with the same results. That
change belongs to candidate 4 (exact radix sorting), which also applies to
`metric_set_cpp`. It is not implemented.

## Reproduce

```sh
export R_LIBS=<dependency library>
Rscript --vanilla benchmarks/tile-benchmark.R <lib> <label> <tile.laz> set3 3 <out> 20
LIDRMETRICS_TILE_MIN_CELL_POINTS=3 Rscript --vanilla benchmarks/tile-benchmark.R <lib> <label> <tile.laz> texture 3 <out> 20
Rscript --vanilla benchmarks/tile-benchmark.R <lib> cpp <tile.laz> set3 1 <out> 20 profile
Rscript --vanilla benchmarks/tile-summary.R <out> legacy cpp
Rscript --vanilla benchmarks/tile-summary.R <follow-up out> cpp opt
```
