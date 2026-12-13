# Reproducing the lidRmetrics benchmarks

From the repository root, install the lidRmetrics revision you want to time
into an isolated R library. Install the package dependencies and `bench`,
`future`, `Lmoments`, `geometry` and, for full mode, `ForestTools` into that
library. On Windows, install `ps` for peak working-set measurement. Select the
library with `R_LIBS_USER` or `R_LIBS`.

```sh
R CMD INSTALL .
Rscript --vanilla benchmarks/benchmark.R smoke
Rscript --vanilla benchmarks/benchmark.R full
Rscript --vanilla benchmarks/benchmark.R full vector-voxels-voxel-0.25
Rscript --vanilla benchmarks/benchmark.R full vector-voxels-voxel-0.25 --peak-only
Rscript --vanilla benchmarks/benchmark.R full vector-set1-density-100 --peak-only
Rscript --vanilla benchmarks/benchmark.R full vector-set2-density-100 --peak-only
Rscript --vanilla benchmarks/benchmark.R full vector-rumple-density-100 --peak-only
Rscript --vanilla benchmarks/benchmark.R full pixel-rumple-megaplot-subcell-0.25 --peak-only
Rscript --vanilla benchmarks/benchmark.R full vector-set3-density-100 --peak-only
Rscript --vanilla benchmarks/benchmark.R full catalog-set3-voxel-0.5 --peak-only
Rscript --vanilla benchmarks/benchmark.R full vector-texture-density-100 --peak-only
Rscript --vanilla benchmarks/benchmark.R full pixel-texture-megaplot --peak-only
Rscript --vanilla benchmarks/rumple-profile.R
Rscript --vanilla benchmarks/kde-profile.R
Rscript --vanilla benchmarks/texture-profile.R
Rscript --vanilla benchmarks/phase8-profile.R
Rscript --vanilla benchmarks/phase8-profile.R dense
Rscript --vanilla benchmarks/phase8-profile.R gapped
```

Set `LIDRMETRICS_BENCH_REVISION` to the installed source commit and
`LIDRMETRICS_BENCH_CPU` to the CPU model. To measure the original package,
extract `git archive aa9f66f957f99b4e938ff874e52936d79e6f3452`, install it
into a separate library, and run the same benchmark driver with that
library first. Compare baseline and candidate runs using the same R,
dependency versions, hardware, mode, and case. Before timing each case, the
driver verifies the installed package against the pinned R reference with
an independent echo2 count by actual return number. To reproduce the
historical Phase 0–3 reports, set `LIDRMETRICS_BENCH_ECHO2=legacy` for the
builds measured in those reports. This selects the verbatim pinned
reference, including its historical echo2 category labels. Both runs in a
timing comparison should use the same setting when their echo2 behavior
matches. For comparisons across the echo2 correction, use each build's
corresponding reference setting.

## Workloads

| Level | Timed work |
| --- | --- |
| Vector | One installed `metrics_*()` call on prepared input vectors, including argument dispatch and result allocation. Smoke covers basic, HOME, voxels and sets 1–3. Full covers the other individual metrics and one-factor density, cutoff, and voxel-size sweeps. It includes 40,000-point runs for sets 1–3, percentiles, dispersion, L-moments, echo, echo2, interval, LAD and KDE, plus a dispersion run with VCI enabled. |
| Pixel | `lidR::pixel_metrics()` on a preloaded cloud, including grouping and raster creation. Smoke covers sets 2 and 3 at 20 m. Full also varies resolution, point density and voxel size for set 3, and runs sets 1–3 on the lidR-distributed `Megaplot.laz`. |
| Catalog | Open a catalog of four generated LAZ files, read/decompress points through 40 m chunks, calculate the metrics at 20 m, merge, and write a 64-bit floating-point GeoTIFF. Smoke covers set 2. Full also varies point density and voxel size for set 3. lidR 4.3.3 uses a 2 m buffer in wall-to-wall mode. Input generation/compression is setup. Each repetition overwrites the same destination. The OS disk cache is warm. |

Full mode compares rumple and set 3 at 1 m and 0.25 m subcell sizes on
synthetic vectors and on 20 m rasters. The separate rumple profile uses the
installed Phase 5A package. It times LAS construction, lidR decimation,
native selection, coordinate copying, XY triangulation, area calculation,
and the public scorer. The profile verifies the selected XYZ coordinates
and score and writes 15-trial summaries beneath `benchmarks/results/`.

The KDE profile times the installed wrapper, `stats::density()` on the
same retained heights, and the peak scan on the estimated curve. It uses
50 repetitions per stage and writes its own summary under `benchmarks/results/`.

The texture profile separates LAS construction, canopy maxima, canopy
interpolation, missing-cell replacement and ForestTools GLCM on 20 m
synthetic plots. It also compares the installed texture wrapper with the
pinned reference on Megaplot at two CHM resolutions. See the
[Phase 6 results](PHASE6.md) for the paired Windows measurements.

Run `Rscript --vanilla benchmarks/rumple-area.R` with Phase 5A installed
and a C++17 toolchain to reproduce the benchmark-only area accumulator.
It compares the area stage, vector calls and Megaplot rasters using the
same triangulation. [Rumple area prototype](RUMPLE-AREA.md)

For Phase 8, select `aa55621` or the candidate library before running
`phase8-profile.R`. With no arguments it times warm rumple, texture, KDE,
break and voxel stages and public calls. The `dense` and `gapped` modes
time one texture call starting with only the lidRmetrics namespace loaded.
Repeat those modes in fresh processes. Use the full benchmark and isolated
peak cases for paired vector, raster and catalog measurements.
[Phase 8 results](PHASE8.md)

Synthetic inputs have fixed seeds, a ground layer and three vegetation
layers. Smoke uses 5 points/m² and full varies one parameter at a time.
Run names appear in the console and in `summary.csv`. The optional case
argument runs one named workload in a fresh R process.

## Megaplot processing time figure

The [dumbbell chart](megaplot-processing-times.svg) compares
the installed original R package at `aa9f66f957f99b4e938ff874e52936d79e6f3452`
with the Phase 8 implementation on `dev` based on `aa55621`. It covers all
15 individual metrics and three metric sets. Both runs used 81,590 points
from the same preloaded `Megaplot.laz`, 20 m raster pixels and the default
metric parameters, including 1 m voxels and rumple and texture subcells.
Each point shows the median of seven warm calls to `lidR::pixel_metrics()`.
Timing includes point grouping, metric calculation and raster output, and
keeps trials with garbage collection.

The paired runs used Windows 11 x64 build 26300, an Intel Core i5-13600K,
R 4.6.1, GCC 14.3.0, lidR 4.3.3, Rcpp 1.1.2, terra 1.9-60, ForestTools
1.0.3, GLCMTextures 0.6.3, geometry 0.5.2, data.table 1.18.6.1 and bench
1.1.4. lidR and data.table each used one thread. `bench::mark()` recorded
R allocations from a profiled call. The allocation column excludes native
memory.

The preflight verifies each installed build against the frozen original R
code. Original echo2 timings use the historical return labels. Phase 8 uses
the approved return-number correction in `metrics_echo2()`, `metrics_set2()`
and `metrics_set3()`. The elapsed comparison records the behavior of each
installed build. [Paired measurements, IQRs and allocations](megaplot-windows.csv)

All 18 preflights passed for each build. The largest absolute difference
from the corresponding reference was `1.774691505e-13`. The original and
Phase 8 medians were 6.31 s and 53.28 ms for voxels, 4.10 s and 373.34 ms
for texture, and 8.23 s and 575.18 ms for set 3. The median for `percabove`
was 27.99 ms in the original build and 28.47 ms in Phase 8. The local raw
trials and metadata are in `results/megaplot-136e447864067/` and
`results/megaplot-285047907d98/`.

Run each benchmark with the corresponding installed library on `R_LIBS`.
Set `LIDRMETRICS_BENCH_REVISION` to the original commit or the Phase 8
revision and `LIDRMETRICS_BENCH_ECHO2` to `legacy` or `return-number`,
respectively. Then run the plotter with the two output summaries.

```sh
Rscript --vanilla benchmarks/benchmark.R megaplot
Rscript --vanilla benchmarks/plot-megaplot.R path/to/original/summary.csv path/to/phase8/summary.csv
```

Run `Rscript --vanilla benchmarks/plot-megaplot.R` with ggplot2 installed to
regenerate the standalone SVG from the tracked data. The figure was rendered
with ggplot2 3.5.0 on R 4.3.3.

### README figures

The two benchmark figures in `README.rmd` are drawn from
[`megaplot-linux.csv`](megaplot-linux.csv), which pairs the original R
package (`aa9f66f`, legacy echo2 labels) with the C++ build at `3bed7dc`
(return-number echo2 labels). Both builds ran the `megaplot` mode above in
sequence, from isolated libraries on Ubuntu 26.04.1 with an Intel Xeon Gold
5218 (shared host, load about 5), R 4.6.1, GCC 15.2.0, lidR 4.3.4 and
ForestTools 1.0.3. All 36 preflights passed, with a largest absolute
difference from the reference of `1.775e-13`. Medians for the original and
C++ builds were 15.94 s and 0.79 s for set 3, 11.93 s and 0.091 s for voxels,
and 8.10 s and 0.74 s for texture. To update the figures, replace the CSV
with the two `summary.csv` files, each prefixed by a `build` column, and
re-render `README.rmd`.

## Results and interpretation

- `summary.csv` contains point counts, parameters, repeat counts, elapsed
  median, IQR and range, allocated R bytes, garbage-collection counts,
  warnings and worst numerical differences. `trials.csv` contains the
  individual elapsed times in seconds. `metadata.txt` records the baseline,
  installed revision, R/dependency versions, machine, and thread settings.
  These files are written under `benchmarks/results/`.
- Preflight runs both implementations, comparing list schema, coordinate
  grid, raster values, counts, and special values. Finite non-count values
  use `abs(actual - reference) <= 1e-10 + 1e-8 * abs(reference)`. Counts are
  exact even when stored as raster doubles. The driver aborts before timing a
  case that fails parity. Both implementations use the same installed
  dependencies, so preserve their versions when comparing results over time.
- Smoke times three repetitions, full times five and Megaplot times seven. The driver warms up
  both paths during preflight. It keeps trials that include garbage collection.
  Use the elapsed IQR and trial data when interpreting noisy cases.
- `bench::mark()` reports bytes allocated by R during one profiled
  invocation. Native memory requires a process measurement. Windows records
  peak working set and Linux records `VmHWM`. On macOS wrap the same command
  with `/usr/bin/time -l` and record maximum resident set size. Process peaks
  include setup and loaded libraries. Normal runs also include the reference
  preflight. For baseline-versus-candidate RSS comparisons, validate parity in
  the normal benchmark first, then launch a fresh `--peak-only` process for the
  same named case and installed revision. It executes just the candidate and
  writes `case.csv` and `metadata.txt`. On macOS, use the wrapper in this mode
  to compare the candidate process peaks.

See [BASELINE.md](BASELINE.md) for the Phase 0 run and
[PHASE1.md](PHASE1.md), [PHASE2.md](PHASE2.md), [PHASE3.md](PHASE3.md),
[PHASE4.md](PHASE4.md), [PHASE5A.md](PHASE5A.md) and [PHASE5B.md](PHASE5B.md)
for native implementation results.

The [performance summary](PERFORMANCE.md) brings the measured workloads and
their comparison baselines together.

## Real-tile benchmark

`tile-benchmark.R` times one shortcut with `pixel_metrics()` on a local
LAS/LAZ tile for one installed build and saves the raster. `tile-summary.R`
pairs two builds, reports median times and speedups, and compares the rasters
layer by layer. Pass `profile` as the eighth argument to record one `Rprof()`
run. See the [Ontario transect results](TILES.md).
