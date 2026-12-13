# Phase 7 coverage and documentation

## Reproducing the line coverage

Use a 64-bit R installation, a GCC/gcov toolchain and an isolated library
with the package's dependencies and covr. The opt-in test materializes an
8 GiB integer vector to check that a count beyond `.Machine$integer.max`
is returned as an R double. Allow free memory for the vector plus R,
the dependencies and the rest of the test process.

```powershell
$env:LIDRMETRICS_TEST_LONG_VECTOR = "true"
Rscript --vanilla benchmarks/coverage.R
```

Run from the repository root. The script writes detailed lines, per-file
totals, language totals and session
metadata to `benchmarks/results/coverage/`. It returns a failure code for
any zero-count line. In the regular suite, the long-vector test is opt-in.
Some GCC hit counts exceed the signed 32-bit range in covr's parsed report.
The script treats the resulting negative counts as executed, just as it
does positive counts.

Coverage is calculated separately for R and C++ with `covr::tally_coverage()`.
It counts package executable lines, including C++ headers. covr omits the
generated Rcpp registration and wrapper files, and the tally selects files
under the package's `R/` and `src/` directories. The test suite exercises
the generated wrappers through the R entry points. Line counts do not
measure all branches or all template instantiations.

## Windows results

Windows 11 x64, R 4.6.1, GCC/gcov 14.3.0, covr 4.1.0, Rcpp 1.1.2,
testthat 3.3.2, lidR 4.3.3, Lmoments 1.3.2, ForestTools 1.0.3 and
GLCMTextures 0.6.3.

| Language | Phase 6 baseline | Phase 7 |
| --- | ---: | ---: |
| R | 573/607 (94.40%) | 606/606 (100%) |
| C++ | 923/932 (99.03%) | 932/932 (100%) |

The R denominator decreased by one when the rumple wrapper removed an
empty-data guard after the preceding height-count guard. The native
histogram now adjusts the appropriate outer edge using the same signed
shift for either closure.

| Language | File | Executed lines |
| --- | --- | ---: |
| R | `R/height_statistics.R` | 14/14 |
| R | `R/metrics_HOME.R` | 16/16 |
| R | `R/metrics_Lmoments.R` | 26/26 |
| R | `R/metrics_basic.R` | 27/27 |
| R | `R/metrics_canopydensity.R` | 23/23 |
| R | `R/metrics_dispersion.R` | 25/25 |
| R | `R/metrics_echo.R` | 56/56 |
| R | `R/metrics_echo2.R` | 28/28 |
| R | `R/metrics_interval.R` | 25/25 |
| R | `R/metrics_kde.R` | 74/74 |
| R | `R/metrics_lad.R` | 33/33 |
| R | `R/metrics_lefsky.R` | 28/28 |
| R | `R/metrics_percabove.R` | 14/14 |
| R | `R/metrics_percentiles.R` | 8/8 |
| R | `R/metrics_rumple.R` | 18/18 |
| R | `R/metrics_sets.R` | 53/53 |
| R | `R/metrics_texture.R` | 43/43 |
| R | `R/metrics_voxels.R` | 37/37 |
| R | `R/utils.R` | 41/41 |
| R | `R/utils_assert.R` | 17/17 |
| C++ | `src/height_distribution.cpp` | 52/52 |
| C++ | `src/height_distribution.h` | 41/41 |
| C++ | `src/heights.h` | 126/126 |
| C++ | `src/raster_grid.h` | 13/13 |
| C++ | `src/rcpp_interface.cpp` | 404/404 |
| C++ | `src/returns.h` | 38/38 |
| C++ | `src/rumple.cpp` | 36/36 |
| C++ | `src/texture.cpp` | 75/75 |
| C++ | `src/vertical_profile.cpp` | 80/80 |
| C++ | `src/vertical_profile.h` | 4/4 |
| C++ | `src/voxels.cpp` | 63/63 |

## Function documentation and verification

The roxygen examples cover the 18 public metric functions and the
re-exported pipe. Each formula shortcut shares the corresponding metric
or set help page. The package and internal Lefsky help pages also contain
runnable examples. Internal documentation lives next to the source
definitions. The following tests provide runnable examples for the
internal helpers, C++ bindings and kernels.

| Internal code | Runnable examples and implementation sources |
| --- | --- |
| Height dispatch, moments, thresholds, density and percentiles | [Phase 1 tests](../tests/testthat/test-phase1.R), [Phase 2 tests](../tests/testthat/test-phase2.R) and the reference pages for [basic](../man/metrics_basic.Rd), [canopy density](../man/metrics_canopydensity.Rd), [percentiles](../man/metrics_percentiles.Rd) and [L-moments](../man/metrics_Lmoments.Rd) |
| Returns, interval names and boundaries, entropy and LAD | [Phase 3 tests](../tests/testthat/test-phase3.R), [echo2 tests](../tests/testthat/test-echo2.R) and the [LAD](../man/metrics_lad.Rd), [interval](../man/metrics_interval.Rd) and [echo](../man/metrics_echo.Rd) help |
| Metric lists and shared context | [Phase 4 tests](../tests/testthat/test-phase4.R), [Phase 5B tests](../tests/testthat/test-phase5b.R) and [set help](../man/metrics_sets.Rd) |
| Aligned selection, KDE and HOME | [Phase 5A tests](../tests/testthat/test-phase5a.R), [Phase 5B tests](../tests/testthat/test-phase5b.R) and the [rumple](../man/metrics_rumple.Rd), [KDE](../man/metrics_kde.Rd) and [HOME](../man/metrics_HOME.Rd) help |
| Sparse and dense voxels, texture, validation and precision fallbacks | [Phase 1 tests](../tests/testthat/test-phase1.R), [Phase 6 tests](../tests/testthat/test-phase6.R), [Phase 7 tests](../tests/testthat/test-phase7.R) and the [voxels](../man/metrics_voxels.Rd), [Lefsky](../man/metrics_lefsky.Rd) and [texture](../man/metrics_texture.Rd) help |

`R CMD build` and `R CMD check --no-manual` passed locally. The check ran
2,252 expectations, all help examples and the vignette. It had zero errors,
zero warnings and two notes for the top-level GPL license file and existing
calls to lidR internals. A separate installed-package audit verified an
example and reference for every export and compared all 18 formula
shortcuts with the pinned reference in `lidR::cloud_metrics()`.
All 20 legacy R fixture hashes matched their pinned Git blobs.

## Dependencies, licensing and compatibility

The direct dependencies still serve the public or compatibility paths.
Rcpp is shared by the bindings and native build. data.table, dplyr,
tidyr and the exported magrittr pipe support the legacy R methods.
rlas supplies LAS headers. lazyeval and glue implement the argument
diagnostics. lidR supplies the spatial and profile operations and supported
fallbacks. Its internal rounding, threshold counters and table functions
are still used to preserve their historical behavior. Lmoments and
ForestTools remain optional for their metrics, geometry supports lidR's
triangulation, terra supplies the raster and test integrations, and sf
supplies the plot example. testthat, knitr and rmarkdown support checks
and the vignette. covr is a development-only measurement tool.

GPL-3 is declared in DESCRIPTION and the repository carries the full
license. The package citation, contributor credits and the attribution
for lidR-derived grid behavior and GLCMTextures remain in the source.
The approved echo2 label change and implications for existing fitted
models are recorded in [NEWS](../NEWS.md). The [performance summary](PERFORMANCE.md)
indexes the measured refactor results.

The Phase 7 smoke run used the checked Windows build, the checked-in
seeds, one lidR thread and one data.table thread, and three timed trials
per workload. All nine vector, raster and catalog cases passed parity
against the pinned R source with the approved echo2 reference correction.
The largest absolute difference was `1.80133685745432e-13`. Set 2 median
times were 0.321 ms for the 2,000-point vector, 108.54 ms for the
8,000-point raster and 1.171 s for the 32,000-point catalog. Their IQRs
were 0.014 ms, 0.99 ms and 0.011 s, respectively.
The smoke run was a verification of the final checkout, with historical
paired timings maintained in the performance summary.

GitHub Actions run 49038977065 verified the last pushed commit `54f8ccf`
on Linux, Windows and macOS. A hosted run for the Phase 7 worktree remains
pending. The declared R 3.5.1 floor also remains unverified. The local
Windows installations are R 4.3.3 and 4.6.1. A minimum-version check needs
an R 3.5.1 installation with a compatible C++17 toolchain and versions of
the check dependencies that support R 3.5.1. For example, the versions
used here of testthat and ForestTools require R 4.1 and R 4.2, respectively.
