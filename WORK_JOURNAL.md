# Work journal — lidRmetrics

Append a dated entry after each substantive development session. See AGENTS.md for required handoff fields. Record actual results, not intended work; retain prior entries.

## 2026-12-11 — Refactor setup

- Task: prepare the dev branch and durable context for local Positron/Codex development.
- Decisions: refactor lidRmetrics first; portable C++ core with thin Rcpp bindings; preserve scientific outputs and public API pending explicit decisions; future lasR integration separate.
- Files: AGENTS.md, PLAN.md, WORK_JOURNAL.md. Baseline main commit aa9f66f957f99b4e938ff874e52936d79e6f3452.
- Checks: static inspection of R implementations, repository tree, DESCRIPTION, historical README benchmark SVGs and lasR metric-engine source. No local compilation, tests or new performance measurements were performed. Historical values are approximate; proposed speedups are hypotheses.
- Open questions: see PLAN.md audit and decision log; particularly voxel vertical rumple, filtering, and edge-case conventions.
- Next: Phase 0 — establish reproducible baseline, test framework and benchmarks in local Positron checkout before changing algorithms.

## 2026-12-12 — Phase 0 baseline and safeguards

- Completed Phase 0 on `dev` at `321148a` with the metric source, namespace exports and generated metric documentation preserved. Verified that all 20 frozen R files match the Git blobs at `aa9f66f957f99b4e938ff874e52936d79e6f3452`.
- Added testthat edition 3, declared existing direct or verification dependencies, and configured Linux, Windows and macOS CI. Windows verification used R 4.6.1 and CRAN binaries in the ignored workspace library. The existing R libraries were left intact. No C++ compiler or `make` was on PATH.
- On the pinned baseline, `R CMD build` succeeded and `R CMD check --no-manual` reported 1 error, 3 warnings and 3 notes. The example error was the obsolete echo2 `MaxReturnNumber` argument. The Phase 0 archive passed `R CMD build` and `R CMD check --no-manual --no-examples` with 1 warning and 4 notes. The vignette built and testthat reported 205 passes, zero failures, zero warnings and zero skips. The remaining warning concerns `KeepReturns` documentation. Hosted CI runs and a minimum-R check remain pending.
- Ran `Rscript --vanilla benchmarks/benchmark.R smoke`, `full`, and `full vector-voxels-voxel-0.25 --peak-only` against the installed pinned package. All 9 smoke and 38 full cases had exact observed parity. In full mode, voxel elapsed medians were 46.4 ms at 1 m and 820 ms at 0.25 m on the same 2,000 points. The 0.25 m case allocated 679 MB in R and reached 616 MiB peak working set in the isolated run. The full run and original checks are recorded in `benchmarks/BASELINE.md`.
- The highest-priority new correctness finding is that echo2 can assign counts to the wrong return number when categories are missing. The report also flags interval denominators and exports, lidR attachment requirements, voxel grid rounding, and Lefsky cutoff wording. Preserve the tested legacy behaviour pending explicit decisions on corrected outputs.
- Files changed include `.Rbuildignore`, `.gitignore`, `DESCRIPTION`, `PLAN.md`, `WORK_JOURNAL.md`, and `.github/workflows/R-CMD-check.yaml`. Added `tests/testthat.R`, `tests/testthat/helper-{expectations,points,reference}.R`, `tests/testthat/test-{legacy,lidR,metrics}.R`, and `tests/testthat/fixtures/legacy/` with its README and complete pinned R source tree. Added `benchmarks/benchmark.R`, `benchmarks/cases.R`, `benchmarks/README.md`, `benchmarks/BASELINE.md`, and `benchmarks/baseline-windows.csv`.
- Next, review the proposed output fixes and confirm a supported C++ toolchain before Phase 1. Start the proof of concept with HOME and basic, then add non-binary voxel-size and projected-coordinate parity cases before switching voxel kernels.

## 2026-12-12 — Windows C++17 toolchain verification

- After the Rtools45 installation, verified R 4.6.1 (ucrt), GCC 14.3.0, and Rcpp 1.1.2 from the isolated workspace library.
- Generated bindings with `Rcpp::compileAttributes()` and ran `R CMD INSTALL --preclean` on a temporary package with `CXX_STD = CXX17`. Compilation used `-std=gnu++17`, and the installed DLL loaded and returned `42L`.
- Updated `PLAN.md` and this journal. The next implementation step is the HOME proof of concept.

## 2026-12-12 — Phase 1 native proof of concept

- Completed HOME, basic and sparse voxel metrics on `dev` with registered Rcpp bindings and a C++17 core. HOME uses one height sort and preserves original order within tied heights. Basic shares centered moment calculations. Voxels remove the Cartesian grid and count the union of occupied rounded coordinates and the regular grid from its axes. R retains the original rounding, axis and histogram routines to preserve decimal-grid and bin behavior. The legacy R paths handle edge cases outside the native paths.
- Restored the missing roxygen export tag for `metrics_interval()` when regenerating the namespace. The installed public export list matched the pinned package. Generated bindings do not initialize R's RNG. The optional echo2 port is scheduled for Phase 3.
- Changed `.gitignore`, `DESCRIPTION`, `NAMESPACE`, `PLAN.md` and `WORK_JOURNAL.md`. Updated `R/metrics_HOME.R`, `R/metrics_basic.R`, `R/metrics_interval.R` and `R/metrics_voxels.R`. Added `R/RcppExports.R`, `R/lidRmetrics-package.R`, `src/Makevars`, `src/RcppExports.cpp`, `src/heights.h`, `src/rcpp_interface.cpp`, `src/voxels.cpp`, `src/voxels.h`, `tests/testthat/test-phase1.R`, `benchmarks/PHASE1.md` and `benchmarks/phase1-windows.csv`.
- Ran `Rcpp::compileAttributes()`, regenerated the namespace with roxygen2 7.3.2, and installed with `R CMD INSTALL --preclean` on R 4.6.1, GCC 14.3.0 and Rcpp 1.1.2. The standalone C++ core passed a syntax check without R headers. All 20 frozen R files matched their pinned Git blobs. An installed candidate passed 950 seeded comparisons against the fixtures in addition to the tracked tests.
- The final `R CMD build` succeeded. `R CMD check --no-manual --no-examples` completed with 274 passing expectations, no test failures, warnings or skips, and the existing package warning for undocumented `KeepReturns` plus four notes. The vignette rebuilt. The check used the same example settings as Phase 0 because of the obsolete echo2 example argument.
- Ran `Rscript --vanilla benchmarks/benchmark.R full` and the isolated 0.25 m `--peak-only` case on both installed packages. All 38 workloads passed. Median wall times went from 0.213 to 0.0201 ms for basic, 7.24 to 0.188 ms for HOME, and 110 to 0.809 ms for 1 m voxels. Megaplot pixel set 3 went from 17.29 to 3.40 s. The 0.25 m voxel case went from 614 to 440 MiB in peak working set. The largest absolute difference was `5.684341886e-14`. The paired results and methodology are in `benchmarks/PHASE1.md`.
- Next, review Phase 1 before starting the shared height statistics in Phase 2. Hosted Linux, macOS and Windows CI results and verification on the declared minimum R version are pending.
