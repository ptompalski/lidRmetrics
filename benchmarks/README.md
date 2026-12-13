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

Synthetic inputs have fixed seeds, a ground layer and three vegetation
layers. Smoke uses 5 points/m² and full varies one parameter at a time.
Run names appear in the console and in `summary.csv`. The optional case
argument runs one named workload in a fresh R process.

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
- Smoke times three repetitions and full times five. The driver warms up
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
