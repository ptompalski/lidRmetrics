# Work journal — lidRmetrics

Append a dated entry after each substantive development session. See
AGENTS.md for required handoff fields. Record actual results, not
intended work; retain prior entries.

## 2026-12-11 — Refactor setup

- Task: prepare the dev branch and durable context for local
  Positron/Codex development.
- Decisions: refactor lidRmetrics first; portable C++ core with thin
  Rcpp bindings; preserve scientific outputs and public API pending
  explicit decisions; future lasR integration separate.
- Files: AGENTS.md, PLAN.md, WORK_JOURNAL.md. Baseline main commit
  aa9f66f957f99b4e938ff874e52936d79e6f3452.
- Checks: static inspection of R implementations, repository tree,
  DESCRIPTION, historical README benchmark SVGs and lasR metric-engine
  source. No local compilation, tests or new performance measurements
  were performed. Historical values are approximate; proposed speedups
  are hypotheses.
- Open questions: see PLAN.md audit and decision log; particularly voxel
  vertical rumple, filtering, and edge-case conventions.
- Next: Phase 0 — establish reproducible baseline, test framework and
  benchmarks in local Positron checkout before changing algorithms.

## 2026-12-12 — Phase 0 baseline and safeguards

- Completed Phase 0 on `dev` at `321148a` with the metric source,
  namespace exports and generated metric documentation preserved.
  Verified that all 20 frozen R files match the Git blobs at
  `aa9f66f957f99b4e938ff874e52936d79e6f3452`.
- Added testthat edition 3, declared existing direct or verification
  dependencies, and configured Linux, Windows and macOS CI. Windows
  verification used R 4.6.1 and CRAN binaries in the ignored workspace
  library. The existing R libraries were left intact. No C++ compiler or
  `make` was on PATH.
- On the pinned baseline, `R CMD build` succeeded and
  `R CMD check --no-manual` reported 1 error, 3 warnings and 3 notes.
  The example error was the obsolete echo2 `MaxReturnNumber` argument.
  The Phase 0 archive passed `R CMD build` and
  `R CMD check --no-manual --no-examples` with 1 warning and 4 notes.
  The vignette built and testthat reported 205 passes, zero failures,
  zero warnings and zero skips. The remaining warning concerns
  `KeepReturns` documentation. Hosted CI runs and a minimum-R check
  remain pending.
- Ran `Rscript --vanilla benchmarks/benchmark.R smoke`, `full`, and
  `full vector-voxels-voxel-0.25 --peak-only` against the installed
  pinned package. All 9 smoke and 38 full cases had exact observed
  parity. In full mode, voxel elapsed medians were 46.4 ms at 1 m and
  820 ms at 0.25 m on the same 2,000 points. The 0.25 m case allocated
  679 MB in R and reached 616 MiB peak working set in the isolated run.
  The full run and original checks are recorded in
  `benchmarks/BASELINE.md`.
- The highest-priority new correctness finding is that echo2 can assign
  counts to the wrong return number when categories are missing. The
  report also flags interval denominators and exports, lidR attachment
  requirements, voxel grid rounding, and Lefsky cutoff wording. Preserve
  the tested legacy behaviour pending explicit decisions on corrected
  outputs.
- Files changed include `.Rbuildignore`, `.gitignore`, `DESCRIPTION`,
  `PLAN.md`, `WORK_JOURNAL.md`, and
  `.github/workflows/R-CMD-check.yaml`. Added `tests/testthat.R`,
  `tests/testthat/helper-{expectations,points,reference}.R`,
  `tests/testthat/test-{legacy,lidR,metrics}.R`, and
  `tests/testthat/fixtures/legacy/` with its README and complete pinned
  R source tree. Added `benchmarks/benchmark.R`, `benchmarks/cases.R`,
  `benchmarks/README.md`, `benchmarks/BASELINE.md`, and
  `benchmarks/baseline-windows.csv`.
- Next, review the proposed output fixes and confirm a supported C++
  toolchain before Phase 1. Start the proof of concept with HOME and
  basic, then add non-binary voxel-size and projected-coordinate parity
  cases before switching voxel kernels.

## 2026-12-12 — Windows C++17 toolchain verification

- After the Rtools45 installation, verified R 4.6.1 (ucrt), GCC 14.3.0,
  and Rcpp 1.1.2 from the isolated workspace library.
- Generated bindings with
  [`Rcpp::compileAttributes()`](https://rdrr.io/pkg/Rcpp/man/compileAttributes.html)
  and ran `R CMD INSTALL --preclean` on a temporary package with
  `CXX_STD = CXX17`. Compilation used `-std=gnu++17`, and the installed
  DLL loaded and returned `42L`.
- Updated `PLAN.md` and this journal. The next implementation step is
  the HOME proof of concept.

## 2026-12-12 — Phase 1 native proof of concept

- Completed HOME, basic and sparse voxel metrics on `dev` with
  registered Rcpp bindings and a C++17 core. HOME uses one height sort
  and preserves original order within tied heights. Basic shares
  centered moment calculations. Voxels remove the Cartesian grid and
  count the union of occupied rounded coordinates and the regular grid
  from its axes. R retains the original rounding, axis and histogram
  routines to preserve decimal-grid and bin behavior. The legacy R paths
  handle edge cases outside the native paths.
- Restored the missing roxygen export tag for
  [`metrics_interval()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_interval.md)
  when regenerating the namespace. The installed public export list
  matched the pinned package. Generated bindings do not initialize R’s
  RNG. The optional echo2 port is scheduled for Phase 3.
- Changed `.gitignore`, `DESCRIPTION`, `NAMESPACE`, `PLAN.md` and
  `WORK_JOURNAL.md`. Updated `R/metrics_HOME.R`, `R/metrics_basic.R`,
  `R/metrics_interval.R` and `R/metrics_voxels.R`. Added
  `R/RcppExports.R`, `R/lidRmetrics-package.R`, `src/Makevars`,
  `src/RcppExports.cpp`, `src/heights.h`, `src/rcpp_interface.cpp`,
  `src/voxels.cpp`, `src/voxels.h`, `tests/testthat/test-phase1.R`,
  `benchmarks/PHASE1.md` and `benchmarks/phase1-windows.csv`.
- Ran
  [`Rcpp::compileAttributes()`](https://rdrr.io/pkg/Rcpp/man/compileAttributes.html),
  regenerated the namespace with roxygen2 7.3.2, and installed with
  `R CMD INSTALL --preclean` on R 4.6.1, GCC 14.3.0 and Rcpp 1.1.2. The
  standalone C++ core passed a syntax check without R headers. All 20
  frozen R files matched their pinned Git blobs. An installed candidate
  passed 950 seeded comparisons against the fixtures in addition to the
  tracked tests.
- The final `R CMD build` succeeded.
  `R CMD check --no-manual --no-examples` completed with 274 passing
  expectations, no test failures, warnings or skips, and the existing
  package warning for undocumented `KeepReturns` plus four notes. The
  vignette rebuilt. The check used the same example settings as Phase 0
  because of the obsolete echo2 example argument.
- Ran `Rscript --vanilla benchmarks/benchmark.R full` and the isolated
  0.25 m `--peak-only` case on both installed packages. All 38 workloads
  passed. Median wall times went from 0.213 to 0.0201 ms for basic, 7.24
  to 0.188 ms for HOME, and 110 to 0.809 ms for 1 m voxels. Megaplot
  pixel set 3 went from 17.29 to 3.40 s. The 0.25 m voxel case went from
  614 to 440 MiB in peak working set. The largest absolute difference
  was `5.684341886e-14`. The paired results and methodology are in
  `benchmarks/PHASE1.md`.
- Next, review Phase 1 before starting the shared height statistics in
  Phase 2. Hosted Linux, macOS and Windows CI results and verification
  on the declared minimum R version are pending.

## 2026-12-12 — Phase 2 implementation and initial verification

- Implemented the shared finite-height context and native core
  statistics on `dev` at `b45fb7d` plus workspace changes. Set 1 uses
  the same kernels as the standalone wrappers and shares one lazily
  sorted height vector. Dispersion retains lidR entropy and VCI, and
  canopy density retains R’s sequence boundaries. Legacy paths cover
  non-finite, unsupported and numerically sensitive cases, including
  L-moment ratios near cancellation.
- Added hand-computed, legacy and set composition tests in
  `tests/testthat/test-phase2.R` alongside the C++ core, bindings and R
  wrapper changes. Regenerated bindings with
  [`Rcpp::compileAttributes()`](https://rdrr.io/pkg/Rcpp/man/compileAttributes.html).
  The installed package compiled using Windows R 4.6.1 and GCC 14.3.0
  and passed the full testthat suite. Added larger vector workloads and
  Megaplot set 1 to the benchmark driver. Paired benchmarks and the
  source-package check are pending.

## 2026-12-12 — Phase 2 completion

- Completed the core-statistics phase on `dev`. The shared set 1 call
  reuses the standalone kernels and sorts retained heights once. R
  generates canopy breaks, computes entropy and VCI, and handles
  L-moment ratios near cancellation and other legacy edge cases. LAD and
  interval retain their existing paths. Standalone basic keeps its
  direct native entry point.
- Changed `R/height_statistics.R`, `R/RcppExports.R`,
  `R/metrics_Lmoments.R`, `R/metrics_canopydensity.R`,
  `R/metrics_dispersion.R`, `R/metrics_percabove.R`,
  `R/metrics_percentiles.R` and `R/metrics_sets.R`. Changed
  `src/height_distribution.cpp`, `src/height_distribution.h`,
  `src/heights.h`, `src/rcpp_interface.cpp` and `src/RcppExports.cpp`.
  Added `tests/testthat/test-phase2.R`. Updated `benchmarks/cases.R`,
  `benchmarks/README.md`, `benchmarks/PHASE2.md`,
  `benchmarks/phase2-windows.csv`, `PLAN.md` and this journal.
- Ran
  [`Rcpp::compileAttributes()`](https://rdrr.io/pkg/Rcpp/man/compileAttributes.html),
  `R CMD INSTALL --preclean`, a C++17 syntax check without R headers,
  and verified all 20 frozen R fixture hashes. The installed candidate
  passed 5,550 additional seeded legacy comparisons. `R CMD build` and
  the vignette rebuild succeeded on Windows.
  `R CMD check --no-manual --no-examples` ran 964 passing expectations
  with zero failures, test warnings or skips. The package check had zero
  errors, the existing `KeepReturns` warning and four notes. Examples
  were excluded using the Phase 1 settings due to the known obsolete
  echo2 example argument.
- Ran `Rscript --vanilla benchmarks/benchmark.R full` and the isolated
  `full vector-set1-density-100 --peak-only` case against installed
  Phase 1 (`b45fb7d`) and Phase 2 builds. All 43 workloads passed parity
  against the pinned R source. The largest absolute difference was
  `3.526345882e-13`. Vector set 1 at 40,000 points went from 14.99 to
  5.42 ms and 7.00 to 2.37 MB of R allocation. Megaplot set 1 went from
  366 to 262 ms. Its catalog counterpart uses set 2 and the catalog
  timing was inconclusive. Peak working set in the isolated vector case
  went from 452.0 to 438.1 MiB. The standalone basic median was 4 µs
  slower in the paired run. The benchmark report and CSV record the
  workload and timing spread.
- Hosted cross-platform CI and testing on the declared minimum R version
  remain pending. Before Phase 3, review return-category labels,
  interval denominators and the other profile findings as separate
  scientific decisions. Start the next authorized implementation with
  targeted tests for exact return and bin behavior.

## 2026-12-12 — Phase 3 implementation and initial verification

- Implemented return counts and vertical profiles on `dev` at `63a8d73`
  plus workspace changes. Retained historical echo2 category positions,
  interval percentages and histogram fuzz, LAD profile alignment, and
  the open top bins used by entropy and VCI. No scientific corrections
  were selected. R continues to generate sequence boundaries and handle
  the legacy edge cases.
- Added boundary and formula tests before and during the port.
  Regenerated the Rcpp bindings and metric documentation, then installed
  the candidate with Windows R 4.6.1 and GCC 14.3.0. The initial full
  suite passed. The final installed candidate passed 6,000 additional
  seeded comparisons, the portable core syntax check passed without R
  headers, and the 20 fixture hashes matched the pinned commit.
- Updated the benchmark driver for high-density return/profile calls and
  VCI. Both initial benchmark runs passed parity. The initial R
  processes used different time zones, so rerun Phase 2 with the
  candidate’s UTC setting before reporting paired timings. The
  source-package check with examples enabled is in progress.

## 2026-12-12 — Phase 3 completion

- Completed Phase 3 on `dev`. The public exports and function signatures
  matched Phase 2. Echo2 still uses sorted category positions, and
  interval percentages use the full retained count. The R fallbacks and
  remaining package code still use the declared dependencies. The echo2
  example uses `KeepReturns`, set documentation lists the argument, and
  CI checks examples again.
- Changed `R/RcppExports.R`, `R/height_statistics.R`,
  `R/metrics_dispersion.R`, `R/metrics_echo.R`, `R/metrics_echo2.R`,
  `R/metrics_interval.R`, `R/metrics_lad.R`, `R/metrics_sets.R`,
  `src/RcppExports.cpp` and `src/rcpp_interface.cpp`. Added
  `src/returns.h`, `src/vertical_profile.cpp`, `src/vertical_profile.h`
  and `tests/testthat/test-phase3.R`. Regenerated
  `man/metrics_echo2.Rd`, `man/metrics_interval.Rd`,
  `man/metrics_lad.Rd` and `man/metrics_sets.Rd`. Updated
  `.github/workflows/R-CMD-check.yaml`, `benchmarks/cases.R`,
  `benchmarks/README.md`, `PLAN.md` and this journal. Added
  `benchmarks/PHASE3.md` and `benchmarks/phase3-windows.csv`.
- [`Rcpp::compileAttributes()`](https://rdrr.io/pkg/Rcpp/man/compileAttributes.html),
  roxygen2 7.3.2, `R CMD INSTALL --preclean --install-tests`, and
  `R CMD build` succeeded. `R CMD check --no-manual` on Windows ran the
  examples and rebuilt the vignette. It reported zero errors, zero
  warnings and four existing notes covering metadata and legacy code.
  Testthat reported 1,946 passes, zero failures, warnings or skips. The
  compiled core also passed a standalone C++17 syntax check. All 20
  pinned fixture blobs matched Git, and the installed candidate passed
  6,000 additional seeded legacy comparisons.
- Ran `Rscript --vanilla benchmarks/benchmark.R full` and the isolated
  `full vector-set2-density-100 --peak-only` case with UTC on the Phase
  2 and Phase 3 builds. All 49 workloads passed reference parity. The
  largest absolute difference was `3.526345882e-13`. Set 2 at 40,000
  points went from 9.345 to 4.714 ms and 7.857 to 0.00586 MB of R
  allocation. Megaplot set 2 went from 453.0 to 208.3 ms. The isolated
  working set went from 448.4 to 445.2 MiB. The VCI-enabled vector
  call’s median increased by 0.079 ms, and the catalog median decreased
  by 85.6 ms. Both changes were within run-to-run spread. See
  `benchmarks/PHASE3.md` for details.
- Next, integrate the set 1 and set 2 components in Phase 4 and retain
  per-metric filter and bin semantics. Hosted CI and verification on the
  declared minimum R version remain pending. Review scientific
  corrections separately before changing established results.

## 2026-12-12 — Approved echo2 label correction

- Committed the verified Phase 3 work on `dev` as `9f2437d` before
  editing the metric. Git had no configured author, so the commit used
  the existing repository author for that invocation. The separate echo2
  correction is in the working tree.
- The native count array is indexed by the actual return number. The R
  wrapper uses those labels and counts numeric fallback inputs by exact
  value. For `c(1, 3, 3)`, `n_return_3` is now `2L` and `n_return_2` is
  `NA_integer_`. The same fix applies to the formula shortcut and sets 2
  and 3, including raster cells. Empty selections still error and now
  give a direct message. Documented the compatibility impact in NEWS
  without changing the pinned reference files.
- Changed `R/metrics_echo2.R`, `src/returns.h`,
  `src/rcpp_interface.cpp`, `man/metrics_echo2.Rd`,
  `man/metrics_sets.Rd`, `NEWS.md`, `PLAN.md` and this journal. Added
  `tests/testthat/test-echo2.R` and updated
  `tests/testthat/helper-reference.R`, `tests/testthat/test-legacy.R`,
  `tests/testthat/test-lidR.R`, `tests/testthat/test-metrics.R` and
  `tests/testthat/test-phase3.R`. Updated `benchmarks/benchmark.R` and
  `benchmarks/README.md` to use an independent corrected echo2 count by
  default and retain the original benchmark reference setting for older
  builds.
- The new regressions reproduced the bug against the Phase 3 build and
  passed against the corrected build. Roxygen regeneration,
  `R CMD INSTALL --preclean --install-tests`, `R CMD build` and
  `R CMD check --no-manual` succeeded on Windows. The check ran the
  examples and vignette and reported 1,939 passing expectations, zero
  failures, warnings or skips, and four pre-existing package notes. Also
  passed 500 seeded echo2 comparisons against independent counts, a
  standalone C++17 header syntax check and verification of all 20
  fixture blobs.
- The full Windows benchmark passed all 49 workloads with the corrected
  reference. Echo2 medians were 0.0694 ms at 2,000 points and 0.1049 ms
  at 40,000 points over five repetitions, with IQRs of 0.0207 and 0.0267
  ms. It recorded zero R allocation in both cases via `bench::mark()`.
  The largest absolute difference across all workloads was
  `3.526345882e-13`. Versions and machine metadata are in the ignored
  `benchmarks/results/full-51786a24251/` run. The Megaplot set 2 case
  also passed on Phase 3 with the historical reference setting in
  `benchmarks/results/full-115ec207b2eef/`.
- Next planned implementation is Phase 4. Hosted CI and minimum-R
  verification remain pending.

## 2026-12-12 — Echo2 correction committed

- Recorded the verified correction and its tests, documentation and
  benchmark reference in the local `dev` commit
  `Fix echo2 return-number labels`. The staged diff passed
  `git diff --cached --check`. Verification results are in the preceding
  entry.

## 2026-12-12 — Phase 4 implementation and initial verification

- Integrated sets 1 and 2 on `dev` at `6599eb0` plus working-tree
  changes. Each supported set call builds one named list from one
  retained-height context. Profile bins can reuse the sorted heights.
  Set 2 counts both return populations in one scan, using the approved
  actual return labels.
- Added boundary, fallback, and custom cloud and raster formula tests.
  Regenerated Rcpp bindings, installed the package with Windows R 4.6.1
  and GCC 14.3.0, and passed the full local testthat suite and the
  standalone core syntax check. The post-correction Phase 3 timing
  baseline passed all 49 benchmark workloads. The candidate timing and
  source-package check are pending.

## 2026-12-12 — Phase 4 completion

- Completed the integrated sets on `dev` based on `6599eb0`. The
  set-level binding shares height sorting and reuses the standalone
  kernels. R generates breakpoints and keeps its formatting for
  requested return labels. The standalone composition covers unsupported
  and numerically sensitive cases. The public API, names, order, types,
  formulas and previously corrected echo2 counts passed parity checks.
- Changed `R/RcppExports.R`, `R/height_statistics.R`,
  `R/metrics_interval.R`, `R/metrics_lad.R`, `R/metrics_sets.R`,
  `src/RcppExports.cpp`, `src/heights.h`, `src/rcpp_interface.cpp`,
  `src/returns.h`, `src/vertical_profile.cpp` and
  `src/vertical_profile.h`. Added `tests/testthat/test-phase4.R`,
  `benchmarks/PHASE4.md` and `benchmarks/phase4-windows.csv`. Updated
  `benchmarks/README.md`, `PLAN.md` and this journal.
- Ran
  [`Rcpp::compileAttributes()`](https://rdrr.io/pkg/Rcpp/man/compileAttributes.html),
  `R CMD INSTALL --preclean --install-tests`, `R CMD build` and
  `R CMD check --no-manual` on Windows. The final source check passed
  2,045 testthat expectations and ran the examples and vignette with
  zero check errors or warnings and four existing notes. The portable
  core passed a C++17 syntax check without R headers. Verified all 20
  pinned fixture hashes, matched exported signatures and shortcuts, and
  passed 3,600 additional seeded set comparisons against Phase 3 with
  zero observed numerical differences.
- Ran the full 49-workload benchmark on the original R build, Phase 3
  and Phase 4. All passed their reference checks. At 40,000 points,
  median time went from 4.039 to 2.740 ms for set 1 and from 4.373 to
  2.545 ms for set 2 compared with Phase 3. Set 2 allocated 3.51 kB in
  R, down from 5.86 kB, and the isolated peak working set moved from
  446.0 to 436.3 MiB. The full-run catalog median increased. Four
  focused runs in reversed build order produced overlapping ranges and
  mixed median changes. Details are in `benchmarks/PHASE4.md`.
- Hosted cross-platform CI and minimum-R verification remain pending.
  Phase 5 starts with profiling KDE and rumple once authorized. The
  rumple threshold behavior still needs separate review before any
  scientific change.

## 2026-12-12 — Catalog timing follow-up

- Investigated the 1.46 to 2.01 s increase in the full-run catalog
  median. Ran
  `Rscript --vanilla benchmarks/benchmark.R full catalog-set2` in four
  fresh Windows R processes, reversing the original-R/Phase-4 order on
  the second pair. All four parity preflights passed. Phase 4 medians
  were 1.168 and 1.146 s, compared with 1.215 and 1.217 s for the
  original R build. The trial ranges overlapped.
- Timed the three catalog stages separately in five diagnostic
  repetitions per build after one warmup. Catalog `pixel_metrics()`,
  which includes reads, processing and raster assembly, took a median
  1.20 of 1.22 s for the original build and 1.13 of 1.14 s for Phase 4.
  The full-run increase did not recur. Its exact source remains
  undetermined. Added the results and local raw-run paths to
  `benchmarks/PHASE4.md`. Changes in this session were limited to that
  report and this journal.

## 2026-12-12 — Phase 4 commit preparation

- Prepared the Phase 4 implementation, tests, benchmark results and
  catalog follow-up for one local commit on `dev`. The working-tree diff
  passed `git diff --check`. Verification results are recorded in the
  preceding entries.

## 2026-12-12 — Split Phase 5 and profile rumple

- Split `PLAN.md` into Phase 5A for the standalone rumple port and Phase
  5B for the remaining set 3 integration and KDE. Reviewed the wrapper,
  installed lidR methods and pinned parity tests. The first C++ step is
  direct selection of the same highest original XYZ points, keeping the
  current scorer as a parity anchor. Replacement of triangulation or
  area code depends on the post-selection profile and parity tests. Set
  3 rumple cutoff behavior still requires separate approval to change.
- Ran `Rscript --vanilla benchmarks/results/phase5-rumple-profile.R`
  with the installed Phase 4 build corresponding to `f1ac1a8`. Used
  Windows 11 x64 on an Intel Core i5-13600K, R 4.6.1, lidR 4.3.3, rlas
  1.10.1, geometry 0.5.2, terra 1.9-60 and bench 1.1.4, with one lidR
  and data.table thread each. The synthetic 20 m plots used seed 8101,
  densities of 5 and 100 points/m², and subcells of 1 and 0.25 m. The
  staged recomposition matched the wrapper exactly on all four cases.
  After warmup, `bench::mark()` kept 15 timed trials per vector stage
  and five per standalone raster call on the preloaded 81,590-point
  Megaplot at 20 m. The recorded allocations cover R memory.
- At 40,000 points, the 1 m run retained 400 points and measured 6.41 ms
  for the wrapper, 2.27 ms for LAS construction, 1.67 ms for decimation
  and 2.31 ms for scoring. The wrapper IQR was 0.47 ms and R allocation
  was 2.73 MB. With 0.25 m subcells, the retained count rose to 6,384
  and the score to 28.10 ms. Megaplot standalone rumple measured 651 ms
  with an IQR of 12 ms and 57.0 MB of R allocation. KDE, voxels and HOME
  measured 103, 78 and 23 ms in separate raster calls. Raw summaries are
  in `benchmarks/results/phase5-rumple-profile.csv` and
  `benchmarks/results/phase5-rumple-pixel-profile.csv`.
- Updated `PLAN.md` and this journal and verified the documentation diff
  with `git diff --check`. The next implementation step is to pin the
  selected-point behavior at grid boundaries and ties, then isolate the
  triangulation and area costs.

## 2026-12-12 — Phase 5A selection and parity tests

- Added `tests/testthat/test-phase5a.R` before the port. The installed
  Phase 4 baseline passed 34 public and reference expectations with two
  expected missing-native-entry errors. Identified the origin, effective
  spacing, right and bottom edge handling, first-winner ties, and
  original point order from lidR 4.3.3 and confirmed the boundary cases
  with explicit selected indices.
- Added the standalone selector in `src/rumple.cpp` and `src/rumple.h`,
  registered it through `src/rcpp_interface.cpp` and updated
  `R/metrics_rumple.R`. The wrapper reuses the numeric scorer and
  retains the LAS path for inputs outside the selector’s supported
  cases.
  [`Rcpp::compileAttributes()`](https://rdrr.io/pkg/Rcpp/man/compileAttributes.html),
  Windows `R CMD INSTALL --preclean --install-tests` and an
  R-independent C++17 syntax check succeeded. The first candidate test
  run matched all reference comparisons and exposed an incorrect
  hand-written expectation for a sparse grid boundary. Corrected that
  fixture. Final tests and paired timing are pending.

## 2026-12-12 — Phase 5A correctness verification

- The targeted tests passed all 47 expectations. In a separate seeded
  run, all 1,000 final outcomes matched the pinned reference, including
  953 exact selected-index comparisons and 34 grids rejected by both the
  selector and lidR. The remaining 13 cases retained at most two points.
  Confirmed warning parity for recycled coordinates and verified all 20
  pinned fixture hashes.
- `R CMD build` needed the Pandoc binary bundled with Positron. With its
  path set for the process, the build and vignette succeeded. Windows
  `R CMD check --no-manual` ran tests, examples and vignette checks with
  four existing notes. Paired benchmarks, process memory runs and the
  scorer profile are underway.

## 2026-12-12 — Phase 5A completion

- Completed the rumple port on `dev` based on `f1ac1a8`. The portable
  selector scans retained bounds before selecting original XYZ points in
  one pass. It uses compact storage for grids no larger than the input
  and sparse storage otherwise. The wrapper calls lidR’s numeric scorer
  with the same point order. The existing LAS workflow covers older lidR
  releases and unsupported inputs. Kept the Phase 4 set 3 cutoff
  semantics.
- Changed `R/metrics_rumple.R`, `R/RcppExports.R`,
  `src/rcpp_interface.cpp` and `src/RcppExports.cpp`. Added
  `src/rumple.cpp`, `src/rumple.h` and `tests/testthat/test-phase5a.R`.
  Updated `benchmarks/cases.R`, `benchmarks/README.md`, `PLAN.md` and
  this journal. Added `benchmarks/rumple-profile.R`,
  `benchmarks/PHASE5A.md`, `benchmarks/phase5a-windows.csv` and
  `benchmarks/phase5a-profile-windows.csv`.
- Ran
  [`Rcpp::compileAttributes()`](https://rdrr.io/pkg/Rcpp/man/compileAttributes.html),
  `R CMD INSTALL --preclean --install-tests`, the portable C++17 syntax
  check, the targeted testthat suite, `R CMD build` and
  `R CMD check --no-manual`. The Windows source check passed 2,092
  expectations, examples and the vignette, with zero errors and warnings
  and four existing notes. All 20 fixture hashes, 953 seeded
  selected-index comparisons and 1,000 seeded final outcomes matched
  their references. The worktree passed `git diff --check`.
- Ran the paired full benchmark, the 15-repetition stage profile and
  isolated working-set cases. All 60 workloads passed with zero observed
  differences in standalone rumple. At 1 m subcells, 40,000-point vector
  rumple went from 7.12 to 2.58 ms and 2.73 to 0.20 MB of R allocation.
  Megaplot raster rumple went from 748 to 372 ms and its set 3 call went
  from 1.084 to 0.726 s. On the 0.25 m raster, R allocation fell by
  24.92 MB and the median peak working set rose by 8.45 MiB across three
  fresh processes per build. Its cause remains undetermined. The vector
  stage profile showed triangulation and area calculation accounted for
  most of the remaining time at fine subcells. See
  `benchmarks/PHASE5A.md` for the complete measurements.
- Hosted cross-platform CI and minimum-R verification remain pending.
  The next planned phase is 5B, beginning with KDE profiling. The set 3
  rumple threshold remains a separate scientific decision.

## 2026-12-12 — Phase 5A commit and area prototype

- Committed the verified Phase 5A work on `dev` as `26b4711`. The staged
  changes passed `git diff --cached --check`. Git had no configured
  author, so the commit used the repository’s existing author identity
  for that invocation.
- Started the approved area experiment after the commit. The benchmark
  prototype uses the same Qhull triangles and lidR cross-product
  formulas. It sums the two required areas without constructing the
  seven-column per-triangle matrix. The hand-computed and degenerate
  cases passed against the Phase 5A reference before the port. Paired
  metrics and timings are pending.

## 2026-12-12 — Rumple area prototype verification

- Completed the benchmark-only C++17 prototype and R harness after the
  Phase 5A commit. Both timing paths use the same native selector and
  Qhull options. The C++ path accumulates 3D and projected areas
  directly in triangle order. The installed package provides the public
  parity reference.
- Ran `Rscript --vanilla benchmarks/rumple-area.R` twice on Windows with
  Phase 5A installed. Hand-computed, degenerate, cocircular and nearly
  collinear cases passed. There were zero observed differences across
  200 seeded meshes, four synthetic workloads and both Megaplot rasters.
  Qhull reported missing points on 100 projected-offset meshes and the
  area routines received the same retained triangles. The installed
  Phase 5A testthat suite passed all 2,092 expectations with zero
  failures, warnings or skips.
- On the reported run, Megaplot medians fell from 350.27 to 270.46 ms at
  1 m and from 499.49 to 335.81 ms at 0.25 m. R allocation moved from
  31.44 to 24.50 MB and from 47.98 to 35.54 MB, respectively. At 40,000
  points with 0.25 m subcells, the precomputed triangle area stage fell
  from 10.44 to 0.034 ms. The 2,000-point vector median at 1 m changed
  direction between runs, with overlapping trial ranges.
- Added `benchmarks/rumple-area.cpp`, `benchmarks/rumple-area.R`,
  `benchmarks/RUMPLE-AREA.md` and `benchmarks/rumple-area-windows.csv`.
  Updated `PLAN.md`, `WORK_JOURNAL.md` and `benchmarks/README.md`. The
  next decision is whether to integrate the area accumulator in the
  package. Cross-platform verification of the prototype remains pending.

## 2026-12-12 — Phase 5B KDE profile and parity baseline

- Started Phase 5B on clean `dev` at `c2e7297`.
  `benchmarks/kde-profile.R` measured the installed Phase 5A wrapper
  with 50 repetitions. At 2,000 and 40,000 unfiltered points, the KDE
  wrapper took 0.495 and 0.901 ms, while the corresponding
  [`stats::density()`](https://rdrr.io/r/stats/density.html) calls took
  0.238 and 0.613 ms. Scanning the estimated curve took about 12 µs.
  Focused the optimization on assembling the peak results.
- Added `tests/testthat/test-phase5b.R` before switching the code. The
  installed Phase 5A package passed all 52 expectations after the
  fixtures accounted for density’s flat top and lidR’s double-coordinate
  requirement. The tests cover KDE options and empty results, exact
  thresholds, rounded voxels, rumple’s full population, HOME fallbacks,
  and lidR cloud and raster formulas. Added set 3 catalog and voxel-size
  workloads to `benchmarks/cases.R`. The next step is to compile and
  measure the integrated candidate.

## 2026-12-12 — Phase 5B integration and correctness verification

- Set 3 uses the set 2 binding for height and return metrics and reuses
  its retained-height sort for HOME. KDE gets the retained heights in
  the original order and calls
  [`stats::density()`](https://rdrr.io/r/stats/density.html) before
  assembling its named output. The rumple and voxel stages keep their
  distinct populations. Regenerated set documentation to describe cutoff
  forwarding.
- Ran
  [`Rcpp::compileAttributes()`](https://rdrr.io/pkg/Rcpp/man/compileAttributes.html),
  roxygen’s Rd generation, `R CMD INSTALL --preclean --install-tests`,
  the targeted testthat suite, a standalone C++17 syntax check, and all
  20 pinned blob checks. `R CMD build` and `R CMD check --no-manual`
  passed on Windows. The check ran examples and the vignette and
  reported 2,144 passing expectations, zero errors and warnings, and
  four existing notes. In separate installed-build comparisons against
  Phase 5A, 400 seeded KDE outcomes matched exactly and 200 seeded set 3
  cases had zero observed numerical differences. Paired timing and
  isolated process memory measurements are underway.

## 2026-12-12 — Phase 5B completion

- Completed the integration on `dev` based on `c2e7297`. Verified
  original-height cutoffs for set 2 components, KDE and HOME, the
  rounded-height cutoff for voxels, and the full-cloud rumple behavior.
  The approved echo2 count correction passed the existing tests. The
  shared path retains the standalone fallbacks and uses lidR’s numeric
  rumple scorer.
- Ran `Rscript --vanilla benchmarks/benchmark.R full` and
  `benchmarks/kde-profile.R` for both installed builds. Both passed the
  69 workload preflights with a maximum absolute difference of
  `3.526345882e-13` against the pinned R reference. The 50-trial KDE
  profile at 2,000 points went from 0.518 to 0.332 ms. Across two
  focused pairs, 40,000-point set 3 medians fell from 13.93 and 13.58 ms
  to 11.78 and 11.50 ms. All 16 focused runs passed parity. The focused
  default catalogs had overlapping trial ranges and opposite changes in
  median. Median Windows peak working sets differed by at most about 1.2
  MiB across three fresh processes per build for each of three
  workloads. See `benchmarks/PHASE5B.md` for allocations, parameters and
  variability.
- Changed `R/RcppExports.R`, `R/metrics_HOME.R`, `R/metrics_kde.R`,
  `R/metrics_sets.R`, `src/RcppExports.cpp`, `src/heights.h`,
  `src/rcpp_interface.cpp` and `man/metrics_sets.Rd`. Added
  `tests/testthat/test-phase5b.R`, `benchmarks/kde-profile.R`,
  `benchmarks/PHASE5B.md`, `benchmarks/phase5b-kde-windows.csv` and
  `benchmarks/phase5b-windows.csv`. Updated `benchmarks/README.md`,
  `benchmarks/cases.R`, `PLAN.md` and this journal. `git diff --check`
  passed.
- Hosted cross-platform CI and minimum-R verification remain pending.
  Phase 6 begins by measuring canopy generation and GLCM separately once
  authorized. The rumple cutoff and triangle-area prototype each remain
  separate decisions.

## 2026-12-12 — Phase 5B verification on dev

- Found Phase 5B already committed on clean `dev` at `6635fa6`. Reviewed
  the integration, fallback tests and cutoff documentation against the
  plan. All 20 legacy R fixtures matched their pinned Git blobs. The
  committed benchmark summaries recorded parity for all 69 cases,
  including 27 set 3 workloads, in both builds.
- Ran `R CMD build` and `R CMD check --no-manual` on Windows with R
  4.6.1 and GCC 14.3.0. The examples and vignette passed. Testthat
  reported 2,144 passes with zero failures, test warnings or skips. The
  package check had zero errors, zero warnings and four existing notes.
- Reran `Rscript --vanilla benchmarks/benchmark.R full <case>` with the
  fresh check installation and five trials per case, using the pinned R
  reference and settings in `benchmarks/PHASE5B.md`. All three
  comparisons passed, with a largest absolute difference of
  `1.801336857e-13`. Candidate medians and IQRs were 11.64 and 0.32 ms
  for the 40,000-point vector, 715.94 and 51.33 ms for the 20 m Megaplot
  raster, and 1,759.74 and 93.02 ms for the catalog with 0.5 m voxels.
  The respective R allocations were 3.56, 67.39 and 27.79 MB. Local
  summaries are in `benchmarks/results/full-83802fc87b90/`,
  `benchmarks/results/full-c2867b329d8/` and
  `benchmarks/results/full-1219c12b98f3/`.
- Updated `PLAN.md` and this journal. Hosted cross-platform CI and
  minimum-R verification remain pending. The next planned implementation
  step is the Phase 6 profile of canopy generation and GLCM.

## 2026-12-12 — Phase 6 profile and scope

- Started from `6635fa6` on `dev` and carried forward the existing Phase
  5B edits to `PLAN.md` and this journal. Added
  `benchmarks/texture-profile.R` and ran it on the installed baseline.
  The staged vector computation matched the public wrapper on all four
  cases. Both Megaplot rasters matched the pinned R reference. The first
  raster attempt exposed lidR’s formula lookup for the local resolution
  argument. Inserted the resolution as a literal before measuring.
- On Windows with one lidR thread, the 40,000-point, 1 m case had 400
  occupied cells and zero gaps. Median canopy generation took 17.54 ms
  within a 26.48 ms wrapper call. At 0.25 m, the same cloud had 16 gaps
  and canopy generation took 17.53 ms. The sparse 2,000-point, 0.25 m
  case had 4,681 gaps and canopy generation took 26.72 ms. Standalone
  GLCM medians ranged from 2.35 to 4.04 ms. Megaplot raster medians were
  3.72 and 5.71 s for 1 and 0.25 m CHM cells. The run is in
  `benchmarks/results/texture-profile-a62c3e88382c/`.
- The next step is to verify native maxima for fully occupied grids and
  evaluate native GLCM on the same rounded heights. Preserve lidR’s
  interpolation for gaps, and route custom canopy algorithms and
  ForestTools options through the existing path.

## 2026-12-12 — Phase 6 completion

- Implemented native canopy maxima for fully occupied, supported
  power-of-two grids with lidR 4.3.3. Reused the aligned grid rules from
  the rumple selector. Default GLCM uses the same 32 grey levels and
  symmetric vertical pairs for terra output with ForestTools 1.0.3 and
  GLCMTextures 0.6.3. Grids with gaps use lidR interpolation. Custom
  algorithms, explicit ForestTools arguments and unsupported
  configurations use the original workflow.
- Added `src/raster_grid.h`, `src/texture.cpp`, `src/texture.h` and
  `tests/testthat/test-phase6.R`. Updated `R/metrics_texture.R`,
  `src/rumple.cpp`, `src/rcpp_interface.cpp`, `benchmarks/cases.R`,
  `benchmarks/README.md`, `PLAN.md` and this journal. Regenerated
  `R/RcppExports.R`, `src/RcppExports.cpp` and `man/metrics_texture.Rd`.
  Added `benchmarks/PHASE6.md`, `benchmarks/phase6-profile-windows.csv`
  and `benchmarks/phase6-peak-windows.csv` alongside the profiler from
  the previous entry.
- Ran
  [`Rcpp::compileAttributes()`](https://rdrr.io/pkg/Rcpp/man/compileAttributes.html),
  roxygen Rd generation, standalone C++17 syntax checks,
  `R CMD INSTALL --preclean --install-tests`, the targeted texture and
  rumple suites, `R CMD build` and `R CMD check --no-manual`. The
  targeted suite passed 122 expectations. The Windows package check
  passed 2,219 expectations, examples and the vignette with zero errors,
  zero warnings and four existing notes. All 20 pinned fixture hashes
  matched. Separate seeded runs passed 240 public outcomes and 400 GLCM
  comparisons.
- Both builds passed the six profile workloads. The 40,000-point, 1 m
  median fell from 26.48 to 0.49 ms. Megaplot medians fell from 3.72 to
  2.55 s at 1 m and from 5.71 to 4.79 s at 0.25 m. In three isolated
  processes per build, median 1 m Megaplot peak working set fell from
  818.57 to 715.86 MiB. The vector peak ranges overlapped. The final
  `Rscript --vanilla benchmarks/benchmark.R full` run passed all 72
  workloads against the pinned R reference, with a maximum absolute
  difference of `3.526345882e-13`. Details are in
  `benchmarks/PHASE6.md`.
- Hosted cross-platform CI and minimum-R verification remain pending for
  release readiness. Phase 7 is the next planned task.

## 2026-12-13 — Phase 6 commit preparation

- Reviewed the Phase 6 working tree on `dev` after the separate
  complexity roadmap commit `54f8ccf`. The recorded Windows package
  check passed 2,219 expectations and the full benchmark recorded parity
  on all 72 cases. The commit collects the Phase 6 work and the pending
  Phase 5B verification notes. Git had no configured author identity, so
  use the existing repository identity for this commit. Phase 7 remains
  the next planned task.

## 2026-12-13 — Phase 7 scope revision

- Updated `PLAN.md` to focus Phase 7 on 100% line coverage in both R and
  C++ and consistent documentation for every function, with runnable
  examples and references. Removed version-bump, release and merge tasks
  from Phase 7. The next step is to measure current coverage and
  inventory the function documentation.

## 2026-12-13 — Phase 7 coverage baseline and documentation inventory

- Started on local `dev` at `c1c16eb` with the existing Phase 7 edits.
  Ran the Phase 6 suite under covr 4.1.0, Windows R 4.6.1 and GCC/gcov
  14.3.0. The baseline covered 573/607 R lines and 923/932 C++ lines.
  Used `TZ=UTC` after the first attempt exposed timezone warnings from
  the Windows host during raster parity tests.
- Confirmed that the last pushed commit, `54f8ccf`, passed the existing
  Linux, Windows and macOS matrix (run 49038977065). The Phase 7 working
  tree still needs its own checks. The available Windows R installations
  are 4.3.3 and 4.6.1.
- Inventoried the public functions, formula shortcuts, legacy paths and
  native bindings. Started the roxygen review and added targeted tests
  for uncovered validation, fallback and precision cases. No benchmark
  timings were collected in this step.

## 2026-12-13 — Phase 7 local verification

- Completed the coverage and documentation work on `dev`. The regular
  suite covers the legacy fallback paths and the opt-in 8 GiB
  long-vector test covers native count promotion beyond R’s integer
  limit.
  `Rscript --vanilla benchmarks/coverage.R benchmarks/results/phase7-coverage`
  with `LIDRMETRICS_TEST_LONG_VECTOR=true` measured 606/606 R and
  932/932 C++ executable lines. covr omits generated Rcpp glue. GCC
  counts that wrap to negative reported values still record execution.
  [Per-file results and
  method](https://ptompalski.github.io/lidRmetrics/benchmarks/PHASE7.md)
- Regenerated help and namespace metadata with roxygen2 7.3.2. The
  namespace and Rcpp generated binding sources matched the initial
  versions. The installed help audit found an alias, runnable example
  and reference for all 37 exports. All 18 formula shortcuts matched the
  pinned reference through
  [`lidR::cloud_metrics()`](https://rdrr.io/pkg/lidR/man/aggregate.html)
  in 36 assertions. All 20 fixture hashes matched `aa9f66f`.
- Ran Windows `R CMD build` and `R CMD check --no-manual` with R 4.6.1
  and GCC 14.3.0. The check passed 2,252 expectations and ran the help
  examples and vignette with zero errors and warnings. The two existing
  notes concerned the top-level GPL license file and three lidR internal
  calls. The R-independent C++17 syntax check and `git diff --check`
  passed.
- Ran `Rscript --vanilla benchmarks/benchmark.R smoke` against the
  checked installation. All nine cases passed parity. The largest
  absolute difference was `1.80133685745432e-13`. Three-trial medians
  for the 2,000-point vector, 8,000-point raster and 32,000-point
  catalog set 2 calls were 0.321 ms, 108.54 ms and 1.171 s. Their IQRs
  were 0.014 ms, 0.99 ms and 0.011 s. The local results are in
  `benchmarks/results/smoke-d48c6a9e7ba7/`. Existing paired timings and
  their baselines are indexed in `benchmarks/PERFORMANCE.md`.
- Removed the redundant empty-data guard after rumple’s height-count
  check, reused the signed histogram shift for either closure, and
  qualified the R fallback calls. The dependency review retains the
  existing dependencies and GPL-3 attribution. `NEWS.md` records
  migration implications of the previously approved echo2 correction.
- The last pushed commit passed all three hosted CI jobs. The Phase 7
  working tree still needs a hosted run. R 3.5.1 and a compatible
  dependency/toolchain combination are unavailable in this workspace, so
  the minimum-version check remains open. Next, verify the Phase 7
  source in the hosted matrix and on the declared minimum R. The
  checklist entry remains open in `PLAN.md`.

Changed files

- Repository root — `.Rbuildignore`, `.gitignore`, `DESCRIPTION`,
  `NEWS.md`, `PLAN.md`, `README.md`, `README.rmd`, `WORK_JOURNAL.md`.
- R — `R/height_statistics.R`, `R/lidRmetrics-package.R`,
  `R/metrics_HOME.R`, `R/metrics_Lmoments.R`, `R/metrics_basic.R`,
  `R/metrics_canopydensity.R`, `R/metrics_dispersion.R`,
  `R/metrics_echo.R`, `R/metrics_echo2.R`, `R/metrics_interval.R`,
  `R/metrics_kde.R`, `R/metrics_lad.R`, `R/metrics_lefsky.R`,
  `R/metrics_percabove.R`, `R/metrics_percentiles.R`,
  `R/metrics_rumple.R`, `R/metrics_sets.R`, `R/metrics_texture.R`,
  `R/metrics_voxels.R`, `R/utils-pipe.R`, `R/utils.R`,
  `R/utils_assert.R`.
- benchmarks — `benchmarks/README.md`, `benchmarks/PERFORMANCE.md`,
  `benchmarks/PHASE7.md`, `benchmarks/coverage.R`.
- man — `man/metrics_HOME.Rd`, `man/metrics_Lmoments.Rd`,
  `man/metrics_basic.Rd`, `man/metrics_canopydensity.Rd`,
  `man/metrics_dispersion.Rd`, `man/metrics_echo.Rd`,
  `man/metrics_echo2.Rd`, `man/metrics_interval.Rd`,
  `man/metrics_kde.Rd`, `man/metrics_lad.Rd`, `man/metrics_lefsky.Rd`,
  `man/metrics_percabove.Rd`, `man/metrics_percentiles.Rd`,
  `man/metrics_rumple.Rd`, `man/metrics_sets.Rd`,
  `man/metrics_texture.Rd`, `man/metrics_voxels.Rd`, `man/pipe.Rd`,
  `man/lidRmetrics-package.Rd`.
- src — `src/height_distribution.h`, `src/heights.h`,
  `src/raster_grid.h`, `src/rcpp_interface.cpp`, `src/returns.h`,
  `src/rumple.h`, `src/texture.h`, `src/vertical_profile.cpp`,
  `src/vertical_profile.h`, `src/voxels.h`.
- vignettes — `vignettes/Custom_metric_sets.Rmd`.
- tests — `tests/testthat/test-phase7.R`.

## 2026-12-13 — Phase 7 commit preparation

- The user requested a local commit on `dev`. Reviewed the worktree and
  confirmed that the changes match the Phase 7 file list above. Git has
  no configured author, so the commit uses the existing repository
  author identity for this invocation. The preceding entry records
  verification and the remaining hosted CI and minimum-R checks.

## 2026-12-13 — Public metric implementation audit

- Reviewed all 18 public metric functions on `dev` at `aa55621`. Traced
  their normal calls and selected fallbacks with
  [`trace()`](https://rdrr.io/r/base/trace.html) in the Windows R 4.6.1
  Phase 7 check installation. Used the seeded package test cloud and a
  fresh R process for texture.
- Confirmed native calculations on ordinary supported inputs for basic,
  percentiles, percabove, L-moments, interval, HOME, echo and echo2.
  Canopy density, dispersion and LAD use native kernels with R-generated
  breaks. The voxel kernel calculates sparse occupancy, Lefsky classes
  and profile summaries while calling lidR rounding and R axis and
  histogram helpers. Named heights, matrix inputs, non-finite values,
  zero LAD extinction and nonzero data.table numeric rounding exercised
  several compatibility paths.
- Sets 1 and 2 used the shared C++ binding. Set 3 additionally used
  native HOME and voxel code, native rumple point selection with lidR
  scoring, and the R KDE path using
  [`stats::density()`](https://rdrr.io/r/stats/density.html). Texture
  used the legacy lidR and ForestTools path on the first call when
  GLCMTextures was unloaded. Subsequent supported calls used C++
  throughout the canopy and GLCM calculations on a complete grid, or
  used lidR canopy generation and C++ GLCM on a gapped grid. The custom
  canopy call used lidR and ForestTools.

## 2026-12-13 — Plan standard C++ calculation paths

- Added Phase 8 in `PLAN.md` for the remaining standard calculations
  that call R or other packages. The phase starts with the measured
  rumple area prototype and covers texture initialization and
  interpolation, default KDE, and the remaining break and voxel helpers.
  It preserves the original reference behavior and custom R fallbacks.
- Moved future lasR integration to Phase 9. Phase 8 calls for standalone
  C++17 verification without R callbacks and paired benchmarks against
  `aa55621`. Its first implementation task is to reproduce the rumple
  area prototype and integrate it with the existing triangle
  connectivity. This session updated `PLAN.md` and this journal. No
  implementation or benchmark runs were part of this planning change.

## 2026-12-13 — Clarify the Phase 8 performance goal

- The user clarified that existing R scripts must keep working with the
  same calls. Revised `PLAN.md` to prioritize measured end-to-end
  speedups through the public R API, preserve compatibility, and keep
  efficient R helpers and compiled dependencies where appropriate.
  Removed callback-free execution as a Phase 8 acceptance criterion.
  Direct native reuse remains separate in Phase 9. Updated this journal
  and checked the documentation diff.

## 2026-12-13 — Phase 8 baseline and implementation start

- Started on `dev` at `aa55621` with the existing Phase 8 edits to
  `PLAN.md` and this journal. Selected the isolated Phase 7 check
  installation for baseline timing and the pinned R fixtures for
  compatibility. Started the full baseline driver followed by the rumple
  area prototype.
- Added a public rumple regression test for projected coordinates, a
  tied maximum and collinear Qhull diagnostics. Started integrating the
  prototype’s area accumulation with the existing triangles. Inspection
  in a fresh process showed that loading lidRmetrics alone leaves the
  lidR raster default uninitialized and loading ForestTools alone does
  not load GLCMTextures. The next steps are to verify the scorer and
  test the default texture path with those namespaces initially
  unloaded.

## 2026-12-13 — Phase 8 profiling and candidate

- The `aa55621` full baseline suite passed all 72 reference comparisons.
  The existing `rumple-area.R` prototype had zero observed difference
  over 200 seeded meshes and both Megaplot comparisons. Raster medians
  were 348.09 to 298.80 ms at 1 m and 531.81 to 409.57 ms at 0.25 m.
  After the area change, 40,000-point fine-subcell Qhull and scoring
  stages measured 18.11 ms and 0.034 ms, respectively.
- Added `benchmarks/phase8-profile.R`. The initially unloaded texture
  backend reached native GLCM in a separate R process. Targeted
  gapped-canopy tests matched lidR’s rounded heights on all tested
  grids. The first rumple test detected a difference in the expression
  printed in a Qhull diagnostic. Restored lidR’s expression so that the
  reported message matches.
- Kept [`stats::density()`](https://rdrr.io/r/stats/density.html), the R
  sequence helpers and lidR coordinate rounding after the stage profile.
  Reused the native histogram bin counter for voxel heights on the
  original rounded coordinates and R axes. Added portable kernel checks
  and started preparing the full Windows verification and final paired
  runs.

## 2026-12-13 — Phase 8 completion

- Completed Phase 8 on `dev` against timing baseline `aa55621`. Rumple
  keeps Qhull connectivity and now accumulates areas in C++. Supported
  texture calls reach the native backend in a fresh process and reuse
  lidR’s interpolator on gapped grids. Native voxel histograms retain
  R-generated axes, lidR rounding and the R fallback for unsupported
  bins. Kept [`stats::density()`](https://rdrr.io/r/stats/density.html)
  and the existing break generation after profiling their costs.
- [`Rcpp::compileAttributes()`](https://rdrr.io/pkg/Rcpp/man/compileAttributes.html),
  roxygen Rd generation, `R CMD INSTALL --preclean --install-tests`, the
  targeted suites, the standalone C++17 kernel executable, `R CMD build`
  and `R CMD check --no-manual` passed. The final check reported 2,304
  testthat passes and ran the examples and vignette with zero errors,
  zero warnings and two notes for the license file and lidR internal
  calls. The latter now includes the version-gated interpolator. All 20
  pinned fixture hashes and all 39 Phase 7 R/C++ snapshot hashes matched
  their respective commits. Across 180 seeded comparisons per metric,
  rumple and voxels matched Phase 7 exactly and texture differed by at
  most `1.421085e-14`. Warnings and messages matched.
- Both `benchmarks/benchmark.R full` runs passed all 72 pinned-reference
  cases. The maximum absolute difference was `3.526345882e-13` in both
  builds. Megaplot medians were 2.85 to 0.36 s for 1 m texture, 599 to
  391 ms for 0.25 m rumple and 915 to 684 ms for fine-subcell set 3. The
  fine texture peak working set was 721.50 to 687.36 MiB. Catalog timing
  varied by workload. The warm and cold `phase8-profile.R` runs, paired
  full timings, isolated memory peaks and local paths are recorded in
  `benchmarks/PHASE8.md`.
- Changed `DESCRIPTION`, `NEWS.md`, `PLAN.md`, `WORK_JOURNAL.md`,
  `R/RcppExports.R`, `R/metrics_rumple.R`, `R/metrics_texture.R`,
  `man/metrics_texture.Rd`, `src/RcppExports.cpp`,
  `src/rcpp_interface.cpp`, `src/rumple.cpp`, `src/rumple.h`,
  `src/texture.cpp`, `src/texture.h`, `src/voxels.cpp`, `src/voxels.h`,
  `benchmarks/README.md` and `benchmarks/PERFORMANCE.md`. Added
  `tests/testthat/test-phase8.R`, `benchmarks/PHASE8.md`,
  `benchmarks/phase8-kernels.cpp`, `benchmarks/phase8-profile.R`,
  `benchmarks/phase8-windows.csv`,
  `benchmarks/phase8-profile-windows.csv` and
  `benchmarks/phase8-isolated-windows.csv`.
- Phase 8 is verified locally. Hosted checks for the current source and
  a compatible R 3.5.1 environment remain pending before release
  readiness. Phase 9 is separately scoped.

## 2026-12-13 — Megaplot processing time figure

- Measured all 15 individual metrics and three sets on the same
  81,590-point Megaplot cloud using 20 m rasters and the default metric
  arguments. `Rscript --vanilla benchmarks/benchmark.R megaplot` ran
  each case seven times in the isolated original R and Phase 8
  installations. All 36 preflights passed with a largest absolute
  difference of `1.774691505e-13` from the reference with the
  corresponding echo2 policy. Raw data and metadata are in
  `benchmarks/results/megaplot-136e447864067/` and
  `benchmarks/results/megaplot-285047907d98/`.
- Created the paired figure with runtime medians and ratios on a log
  axis. Voxels fell from 6.31 s to 53.28 ms, HOME from 603.43 to 37.04
  ms, set 3 from 8.23 s to 575.18 ms, and texture from 4.10 s to 373.34
  ms. The `percabove` median rose slightly, from 27.99 to 28.47 ms. Kept
  the historical SVGs for reference.
- Generated the figure with `benchmarks/plot-megaplot.R`, verified it
  also regenerates from the tracked CSV, inspected the rendered chart,
  and regenerated the README benchmarking section from `README.rmd`. The
  nine-case benchmark smoke run and `git diff --check` passed. The
  figure and methodology are now linked from `PLAN.md`.
- Changed `README.rmd`, `README.md`, `PLAN.md`, `WORK_JOURNAL.md`,
  `benchmarks/README.md`, `benchmarks/benchmark.R` and
  `benchmarks/cases.R`. Added `benchmarks/plot-megaplot.R`,
  `benchmarks/megaplot-windows.csv` and
  `man/figures/megaplot-processing-times.svg`.

## 2026-12-13 — Standalone ggplot dumbbell chart

- Rebuilt the comparison as a horizontal ggplot2 dumbbell chart. The
  chart uses the timing column labels `Original R` and
  `C++ implementation`, and omits the subtitle and caption. Reused the
  36 published timing summaries. Restored the earlier README
  benchmarking section in `README.md` and `README.rmd` and moved the
  generated figure from `man/figures/megaplot-processing-times.svg` to
  `benchmarks/megaplot-processing-times.svg`.
- Ran `benchmarks/plot-megaplot.R` with the existing ggplot2 3.5.0 on R
  4.3.3. Checked all 18 horizontal segments, the three numeric columns,
  the requested headers and the absent subtitle and caption in the built
  plot. Inspected the rendered preview. `git diff --check` passed.
  Updated `PLAN.md`, `WORK_JOURNAL.md`, `benchmarks/README.md` and
  `benchmarks/plot-megaplot.R`.

## 2026-12-13 — Phase 8 commit preparation

- Added the standalone Megaplot figure link to `NEWS.md` and verified
  that it resolves in the repository. The user requested a local commit.
  The pending changes on `dev` contain Phase 8, its verification, and
  the Megaplot benchmark and chart. Git has no configured author
  identity, so the commit uses the existing repository identity for this
  invocation.

## 2026-12-13 — Release-readiness audit

- Audited `DESCRIPTION`, the R runtime and fallback paths, tests, help,
  the README, the vignette and CI on `dev` at `87889f8`. All nine
  Imports and nine Suggests have current uses. The declared R 3.5.1
  floor remains unverified. The latest installed dependency versions
  used for the local audit include Imports requiring newer R.
- Parsed all 19 Rd topics with
  [`tools::parse_Rd()`](https://rdrr.io/r/tools/parse_Rd.html) and
  matched the 37 namespace exports to topics with examples and
  references. Ran the README usage chunk and verified the interval
  output names with the Phase 8 Windows build. The README has obsolete
  interval output names and its benchmark chunks read two missing CSV
  files. The tracked Phase 8 benchmark inputs and figure can replace
  those render-time inputs.
- Verified GitHub Actions run 49056900239 and inspected the Linux,
  Windows and macOS logs. Each job passed with 2,254 passing
  expectations, two lidR 4.3.3-specific skips and two check notes. All
  three jobs used lidR 4.3.4. The version-gated canopy and rumple
  scoring paths need parity checks before enabling them on lidR 4.3.4.
- Ran `covr::package_coverage()` on Windows with R 4.6.1, covr 4.1.0,
  GCC/gcov 14.3.0 and lidR 4.3.3. The regular suite covered 649/653 R
  lines and 978/982 C++ lines. Verified that filtering the Cobertura
  report to package sources gives 99.51% combined coverage. The optional
  8 GiB long-vector test was disabled. The coverage reports are under
  the ignored `benchmarks/results/phase8-coverage-audit/` directory.
- Updated `PLAN.md` and this journal. `git diff --check` passed. Next,
  verify whether the 4.3.3 optimizations remain equivalent on 4.3.4 and
  agree on the oldest supported R version to test. Document the
  dependency requirements and refresh the README before regeneration.
  The badge instructions use the existing GitHub check workflow and a
  separate covr job.

## 2026-12-13 — R minimum, CI badges and lidR 4.3.4 verification

- Declared R 4.2.0 in `DESCRIPTION` and added an exact-version Windows
  job to `.github/workflows/R-CMD-check.yaml`. This floor aligns with
  current ForestTools and the start of the Windows UCRT toolchain. The
  minimum-version job remains pending on GitHub. Kept the magrittr
  import for the public `%>%` re-export and refreshed the package
  description and release notes.
- Confirmed the user’s `dev` check badge returned HTTP 200 and showed
  passing. Regenerated `README.md` from `README.rmd` with the badge,
  corrected interval output names, documented optional dependencies for
  the main examples and replaced the missing benchmark inputs with links
  and tracked historical plots.
- Confirmed covr 4.1.0 was already installed in the isolated R library
  and installed usethis 3.2.2 there. Ran
  `usethis::use_github_action("test-coverage", ref = "v2")` and adapted
  `.github/workflows/test-coverage.yaml` for `dev` and `main`. Locally
  ran the workflow’s coverage code with lidR 4.3.4. It covered 649/653 R
  lines and 978/982 C++ lines, or 99.51%, with the long-vector test
  disabled. The workflow saves Cobertura as an artifact and uploads to
  Codecov when `CODECOV_TOKEN` is set. Hosted execution and Codecov
  activation remain pending.
- Compared lidR 4.3.3 and 4.3.4 wrapper bodies and enabled the native
  paths on 4.3.4 in `R/metrics_rumple.R` and `R/metrics_texture.R`.
  Extended the version-specific canopy checks in
  `tests/testthat/test-phase6.R` and `tests/testthat/test-phase8.R`.
  Regenerated `man/lidRmetrics-package.Rd` and `man/metrics_texture.Rd`
  with roxygen2. `R CMD build` and `R CMD check --no-manual` passed on
  Windows R 4.6.1 with lidR 4.3.4. The check ran all 2,304 expectations,
  examples and the vignette, with zero errors, zero warnings and the
  existing notes for the license file and lidR internals. Both targeted
  suites also passed with lidR 4.3.3.
- Paired Megaplot raster verification compared `87889f8` and the new
  build on the same Windows 11 i5-13600K host, R 4.6.1, GCC 14.3.0, lidR
  4.3.4, ForestTools 1.0.3 and GLCMTextures 0.6.3. Used 81,590 points,
  20 m output cells, one lidR and one data.table thread, and seven bench
  trials per case. All four rasters matched exactly in values, missing
  cells, extent, dimensions and band names. With 1 m subcells, median
  rumple fell from 345 to 248 ms and texture from 2.37 to 0.32 s. With
  0.25 m subcells, median rumple fell from 616 to 330 ms and texture
  from 4.17 to 1.84 s. Raw trials, IQRs and R allocation measurements
  from `bench::mark()` are under
  `benchmarks/results/release-readiness-verification/`. Process peak
  memory was not measured.
- Updated `PLAN.md` and `NEWS.md` alongside the files above.
  `git diff --check` passed. Next, run the new hosted matrix and connect
  Codecov to publish the coverage badge.

## 2026-12-13 — Remove the direct magrittr dependency

- Replaced all package `%>%` pipelines with base R `|>` in
  `R/metrics_HOME.R`, `R/metrics_lefsky.R`, `R/metrics_voxels.R` and
  `R/utils.R`. Removed magrittr from `DESCRIPTION` and deleted the
  re-export in `R/utils-pipe.R`. Regenerated `NAMESPACE` and removed
  obsolete `man/pipe.Rd` with roxygen2. Recorded the compatibility
  change in `NEWS.md` and `PLAN.md`.
- Updated `tests/testthat/helper-reference.R` to source the identical
  `%>%` operator from dplyr for the frozen R implementations. The
  fixture files are unchanged. dplyr still brings magrittr in
  transitively.
- Verified the installed namespace has the 36 documented metric exports
  and no magrittr import. All 240 seeded comparisons of the HOME and
  voxel fallback paths were identical to the frozen reference.
  `R CMD build` and `R CMD check --no-manual` on Windows R 4.6.1 with
  lidR 4.3.4 passed all 2,304 expectations, the examples and the
  vignette, with the two existing notes for the license file and lidR
  internals. `git diff --check` passed. The hosted matrix remains the
  next verification step.

## 2026-12-13 — Release preparation commit

- The user requested a local commit on `dev`. Reviewed the pending R
  minimum, CI and Codecov workflows, README, lidR 4.3.4 fast paths and
  magrittr removal. The package verification is recorded above. Git has
  no configured author identity, so this commit uses the previous
  commit’s author for this invocation. Hosted R 4.2.0 verification and
  the first Codecov upload remain pending.

## 2026-12-13 — Fix Ubuntu and minimum-R checks

- Reviewed the failing hosted check run 49060955086 for `3ee4caa`. The
  Ubuntu rumple differences were one double-precision step. Changed
  `tests/testthat/test-phase5a.R` to use the existing tolerance-based
  reference comparison, which still checks warnings, types, names and
  non-finite values exactly. Verified the reported values pass and a
  materially different score or name fails.
- The hosted R 4.2.0 lane paired the Windows lidR 4.1.1 binary with rlas
  1.10.1, whose polygon interface no longer accepts the WKT argument
  passed by old lidR. Set `lidR=?source` for this lane in
  `.github/workflows/R-CMD-check.yaml`. The equivalent pak resolution on
  workspace-local R 4.2.0 selected and built lidR 4.3.4. It read all
  81,590 Megaplot points with rlas 1.10.1 and built the vignette.
- Adapted `tests/testthat/test-phase6.R` to check the hand-computed
  texture values when GLCMTextures 0.4.1 also returns `glcm_SA`, with
  full-schema parity still covered by the reference test. Adapted
  `tests/testthat/test-phase2.R` to verify the result or error from the
  installed Lmoments fallback, including the `sort(): detected NaN`
  error from Lmoments 1.3-1 on R 4.2.0. Metric implementations and the
  frozen reference were untouched.
- `R CMD build`, `R CMD check --no-manual` and `git diff --check`
  passed. Windows R 4.2.0 had 2,308 passing expectations and one native
  GLCM test skipped because this job uses GLCMTextures 0.4.1. Windows R
  4.6.1 had 2,318 passing expectations and no skips. Both local checks
  ran the examples and vignette with zero errors, zero warnings and the
  two existing notes. The local toolchain was Rtools45. The updated
  hosted Ubuntu and Windows R 4.2.0 jobs still need to run.

## 2026-12-13 — CI fixes commit

- The user requested a local commit on `dev`. Reviewed the five pending
  files and verified the three changed test files against both tested
  source snapshots. Reused the previous commit’s author identity for
  this invocation because Git has no configured identity. Hosted
  verification remains pending.

## 2026-12-13 — Real-tile benchmark on Linux (Ontario transects)

- Task: measure the speedup of the C++ build over the original R package
  on real ALS tiles, then find further optimization candidates. No
  package code changed.
- Installed dependencies into the ignored
  `benchmarks/results/ontransects/lib-deps` with pak, the pinned
  `aa9f66f` into `lib-legacy` and `dev` at `23385c1` into `lib-cpp`.
  Ubuntu 26.04.1, Xeon Gold 5218, R 4.6.1, GCC 15.2.0, lidR 4.3.4.
- Added `benchmarks/tile-benchmark.R`, `benchmarks/tile-summary.R` and
  `benchmarks/TILES.md`, and linked them from `benchmarks/README.md`.
  Ran all 18 shortcuts plus a `null` lidR overhead formula at 20 m on
  three 1 km² tiles with 1.2 M, 36.5 M and 64.8 M points. 79 of 81 jobs
  succeeded. Set 3 went from 222.6 to 8.8 s, 341.7 to 30.4 s and 397.7
  to 42.6 s. Simple metrics are close to the lidR floor of 5.0–8.8 s on
  the dense tiles.
- Parity: all 56 raster pairs matched names and dimensions, with a
  maximum absolute difference of 1.8e-12. The only missing-value
  differences were `n_return_4` from the approved echo2 correction.
- Found that texture fails in both builds on the sparse tile with a GEOS
  degenerate-hull error from the lidR gap-filling path. This is
  pre-existing and needs a policy decision.
- Profiling found these candidates, pending user approval:
  1.  The native set declines whenever L-moments declines (constant or
      near-zero heights), and then recomputes the whole set through the
      composed R path. This affected 43% of cells on tile B. Keep the
      native set and delegate only L-moments.
  2.  Voxels: move lidR rounding into C++, sort integer voxel keys
      instead of double tuples, and reproduce
      [`seq()`](https://rdrr.io/r/base/seq.html) without R callbacks.
  3.  Standalone HOME: sort contiguous (height, index) pairs as the
      shared path does.
  4.  Faster exact sorting in `metric_set_cpp`.
  5.  Texture gap filling in C++, which needs parity checks against lidR
      KNN-IDW and the GEOS buffer.
  6.  KDE density in C++, which needs a tolerance policy.
  7.  Lazy deparsing in the assertion helpers. Rumple time is mostly
      Qhull; replacing it would change triangulation in cocircular
      cases.
- Next: agree which candidates to implement. Each needs targeted parity
  tests and a paired rerun of this tile benchmark.

## 2026-12-13 — Real-tile follow-up optimizations (candidates 1, 2, 3, 7)

- Task: the user approved real-tile candidates 1–3 and 7 (“yes, agree,
  continue with options 1-3 and 7”). All are internal and must keep
  outputs identical.
- L-moments: `set_result()` now writes NA placeholders when only
  L-moments decline and marks their position with a `lmoments_fallback`
  attribute. `fill_declined_lmoments()` in `R/metrics_sets.R` replaces
  them through `metrics_Lmoments_legacy()`, the same code the composed
  fallback reached.
- Voxels: `occupied_voxels()` now applies lidR’s rounding
  (`round(x / size) * size`, as in lidR `roundc`). It marks occupancy on
  a dense key grid when compact, otherwise sorts packed 64-bit keys, and
  falls back to the tuple sort for keys beyond 2^50. `regular_axis()`
  reproduces the double branch of `seq.default(by =)`, and unsupported
  spans return to the legacy path. `voxels_cpp()` takes an optional
  `axis` override that tests use to reach decline and
  [`hist()`](https://rdrr.io/r/graphics/hist.html) diagnostics. This
  departs from the Phase 8 choice to keep R rounding and sequences;
  recorded in PLAN.md.
- Standalone HOME sorts (height, index) pairs. Assertions capture
  [`lazyeval::expr_find()`](https://rdrr.io/pkg/lazyeval/man/expr_label.html)
  and deparse only on error, which keeps the messages the same (checked
  through nested calls).
- Tests: added L-moment decline sets and dense, tie, sparse, integer and
  wide-key voxel cases with an assertion-message test to
  `test-phase8.R`, and updated the two `voxels_cpp()` calls in
  `test-phase7.R` and `test-phase8.R`. Full `devtools::test()` passed
  with no failures or skips.
  `devtools::check(document = FALSE, manual = FALSE)` gave 0 errors, 0
  warnings and 3 notes: top-level files, `:::` imports and the host’s
  `-mno-omit-leaf-frame-pointer` flag. Reverted unrelated roxygen 8.1.1
  churn in `DESCRIPTION` and `man/`.
- Paired tile rerun of `lib-cpp` (`23385c1`) against `lib-opt` (working
  tree), three repeats, six concurrent jobs: all 21 rasters identical.
  Set 3: A 9.04→6.60 s, B 29.75→22.26 s, C 40.85→32.21 s. Voxels:
  0.83→0.49, 11.43→6.63, 20.20→11.63 s. Sets 1–2 on A ran 2.2× faster.
  HOME gained about 0.3 s per tile only. Details in
  `benchmarks/TILES.md`.
- Offline microbenchmark: a stable LSD radix sort makes the HOME kernel
  2.4× faster (8.27→3.42 s on synthetic tile-C-sized cells) with
  identical results. This is candidate 4 and still needs approval.
- Changed files: `R/metrics_sets.R`, `R/metrics_voxels.R`,
  `R/utils_assert.R`, `R/RcppExports.R`, `src/RcppExports.cpp`,
  `src/rcpp_interface.cpp`, `src/heights.h`, `src/voxels.cpp`,
  `src/voxels.h`, `tests/testthat/test-phase7.R`,
  `tests/testthat/test-phase8.R`, `benchmarks/TILES.md`, `PLAN.md`,
  `WORK_JOURNAL.md`. Nothing committed.
- Next: decide on candidate 4 (exact radix sort for HOME and
  `metric_set_cpp`), then rerun hosted CI on Linux, Windows and macOS
  before committing.

## 2026-12-13 — NEWS.md: lead with the C++ refactor

- The user asked to make the C++ refactor the main NEWS item, state the
  measured speedup and state that metric values are unchanged.
  Restructured the development section of `NEWS.md` into a C++ section
  and “Other changes”. Speedups come from `benchmarks/TILES.md` (set 3
  12.3–33.7×, voxels 25–337×, sets 1–2 2.9–6.6× against `aa9f66f`,
  cross-run ratios). The parity statement cites the maximum absolute
  difference of 1.8e-12 and names the echo2 label fix as the only
  intended change. Documentation only; no checks run.

## 2026-12-13 — README benchmark figures from the C++ build

- The user asked to update the README benchmark graphs to use the new
  C++ functions. The tracked Megaplot data predated the real-tile
  follow-up optimizations, so the Megaplot benchmark was rerun.
  `3bed7dc` was installed into the ignored
  `benchmarks/results/ontransects/lib-head`, and `benchmark.R megaplot`
  was run sequentially against it and `lib-legacy` (`aa9f66f`, legacy
  echo2) on the shared Linux host (Xeon Gold 5218, R 4.6.1, lidR 4.3.4,
  load about 5). All 36 preflights passed, with a maximum absolute
  difference of 1.775e-13. Original/C++ medians: set 3 15.94/0.79 s, set
  2 1.08/0.29 s, set 1 0.70/0.23 s, voxels 11.93/0.091 s, texture
  8.10/0.74 s, HOME 1.24/0.057 s. Raw results are in the ignored
  `benchmarks/results/megaplot-3674254843f08` (original) and
  `megaplot-3692936cc9540a` (C++).
- Added the tracked `benchmarks/megaplot-linux.csv`. `README.rmd` now
  draws two ggplot2 lollipop charts from it, with original R and C++
  points and speedup labels (individual metrics and sets). Rendered
  `README.md`, `man/figures/benchmark-metrics-1.svg` and
  `man/figures/benchmark-sets-1.svg`. Removed the historical
  `man/figures/unnamed-chunk-{4,5}-1.svg`. The local pandoc inserted
  blank lines into the trailing HTML comment block, so that block was
  restored from the previous `README.md`.
- Documented the data in `benchmarks/README.md` (“README figures”) and
  updated the historical-figures note in `PLAN.md`. No package code
  changed and no tests were run. Nothing committed.

## 2026-12-13 — Pre-PR review: CI failure diagnosed

- Hosted R CMD check run 49151932123 for `3bed7dc` failed on
  ubuntu-latest (x86_64) and macos-latest (arm64) and passed on both
  Windows lanes, including R 4.2.0. Four voxel parity tests failed, all
  with 0.3 m voxels: `test-phase1.R:68` case 2, `test-phase8.R:69`, and
  `test-phase8.R:111` dense and sparse. Both locally built variants
  passed (`load_all()` and the default `-O2` install).
- Reproduced the identical failures locally by installing with
  `-O2 -mfma -ffp-contract=fast`. Cause: `regular_axis()` in
  `src/voxels.cpp` computes `from + j * by`, which compilers may
  contract to an FMA. R’s
  [`seq.default()`](https://rdrr.io/r/base/seq.html) rounds the product
  and the sum separately, so some grid coordinates differ by one ulp and
  the grid-union counts change. The fix needs to stop contraction there,
  either in code or with `-ffp-contract=off`, plus a check for other
  contraction-sensitive expressions. Not yet implemented; awaiting the
  user’s go-ahead.
- Other pre-PR items: commit the pending docs and figures, then decide
  on the version number (0.1.5 now, candidate 0.2.0 in PLAN.md) and the
  matching NEWS heading and README text.

## 2026-12-13 — FMA fix in voxel axes and 0.2.0 version bump

- The user approved the voxel CI fix, version 0.2.0 and a local commit.
  In `regular_axis()` (`src/voxels.cpp`), `j * by` is now stored in a
  `volatile` double before `from` is added. This keeps the two roundings
  of [`seq.default()`](https://rdrr.io/r/base/seq.html) and stops FMA
  contraction. Applied in code rather than with a `-ffp-contract=off`
  Makevars flag, to avoid non-portable compiler flags.
- Audit: a build with `-O2 -mfma -ffp-contract=fast` failed only the
  four voxel tests before the fix. After the fix it passed the full
  suite (2,390 expectations, 0 failures and 0 skips), so no other
  contraction-sensitive parity was found. `devtools::test()` on the
  normal build passed with the same totals. `R CMD build` and
  `R CMD check --no-manual` of 0.2.0 gave 0 errors, 0 warnings and the 2
  existing notes (LICENSE and `:::` imports).
- Version: `DESCRIPTION` is now 0.2.0 and the NEWS heading is
  `lidRmetrics 0.2.0`. `README.rmd` no longer says “development version”
  and cites 0.2.0. Re-rendered `README.md`, restoring the trailing
  comment block as before.
- Next: push `dev` when requested and confirm hosted CI is green on
  Ubuntu, macOS and both Windows lanes. Then tick the R 4.2.0 checkbox
  in PLAN.md and open the PR from `dev` to `main`.

## 2026-12-13 — Codecov badge

- After PR \#28 was merged, the user asked why no coverage badge
  appeared. The coverage workflow uploads to Codecov, which reports
  99.48% (1,733 of 1,742 lines) for merge commit `45ec2ef` on `main`,
  and the badge SVG is served. The README simply had no Codecov badge.
  Added it after the R CMD check badge in `README.rmd` and the same line
  in `README.md`, without re-rendering. Committed locally on `dev`, not
  pushed.

## 2026-12-13 — README citation formatting

- Formatted metric references in README.rmd as `**Reference:**`
  APA-style entries with italic journal/volume and DOI links (van Ewijk
  et al. 2011, Woods et al. 2008, Lefsky et al. 1999, McGaughey 2021,
  LAStools lascanopy); ForestTools sentence now links to the package
  with
  [`ForestTools::glcm()`](https://rdrr.io/pkg/ForestTools/man/glcm.html).
- Corrected van Ewijk title (“lidar-derived indices”); replaced dead
  lastools.org HOME link (404) with the LAStools GitHub lascanopy README
  (200). DOIs verified via doi.org/Crossref.
- Re-rendered README.md (lib-deps R_LIBS); restored trailing HTML
  comment block; benchmark SVGs unchanged.
- Next: push dev and merge to main so badge and citations appear on
  GitHub; consider switching R CMD check badge from `?branch=dev` to
  main.

## 2026-12-13 — R CMD check badge points to main

- Changed the R CMD check badge in README.rmd and README.md from
  `?branch=dev` to `?branch=main` (workflow runs on main pushes; latest
  main run 49174065674 passed). One-line edit applied to both files; no
  re-render needed.
