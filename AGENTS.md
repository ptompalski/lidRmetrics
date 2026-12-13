# AGENTS.md — lidRmetrics

Guidance for Codex and other coding agents working in this R package
(including from Positron). The repository is the durable project
context; do not rely on a previous chat.

## Project and scope

lidRmetrics provides forestry-oriented airborne laser scanning (ALS)
point-cloud metrics for area-based, plot and tree-level applications
through the lidR metric functions. See DESCRIPTION for the current
version (0.1.5 at refactor baseline), GPL-3 licence, README.md,
vignettes/Custom_metric_sets.Rmd and R/metrics\_\*.R for existing
definitions and usage. Documentation:
<https://ptompalski.github.io/lidRmetrics/>.

The current development effort is a backward-compatible performance
refactor using a portable C++ core and a thin Rcpp interface. See
[PLAN.md](https://ptompalski.github.io/lidRmetrics/PLAN.md) for the full
roadmap, audit, acceptance criteria and decisions requiring review.
Long-term goal: reuse the same C++ algorithms directly in lasR
(<https://github.com/r-lidar/lasR>), without per-cell R callbacks. This
does not authorize modifying lasR or starting a separate package.

## Before starting a task

- Read this file, PLAN.md, WORK_JOURNAL.md, DESCRIPTION and the relevant
  R source, tests and docs. Check git status, branch, current diff and
  recent commits. Do not overwrite unrelated work.
- Work on dev (or an explicitly agreed task branch based on dev); main
  is the stable branch. Do not merge into main, publish a release or
  push changes unless requested. Do not force-push, reset or delete
  others’ work. Use descriptive, small commits when authorized.
- Identify the next agreed task in the plan; keep changes narrowly
  scoped. Ask for a decision before changing scientific definitions,
  public output schema, or default behaviour. Do not automatically
  implement all proposed phases.
- Prefer existing code and straightforward solutions. Do not add
  dependencies or infrastructure without a concrete need. Preserve
  original attribution, GPL-3 and citations.

## Scientific and API conventions

- Scientific fidelity comes first. Existing R implementations and cited
  publications are reference evidence, not automatically proof that
  every definition is correct. Preserve current formulas, units, naming,
  argument order/defaults, named list structure, output order and
  formula shortcuts (e.g. .metrics_set1) unless an explicit, documented
  fix is approved.
- Keep compatible with lidR::pixel_metrics(), cloud_metrics() and custom
  metric combinations. Normalized Z is in metres; XY use the input
  coordinate units (normally metres); respect each metric’s specific
  threshold and return-count denominator. Never silently alter percent
  vs fraction, sample vs population moments, quantile interpolation, bin
  closures, voxel rounding/grid origin, return filtering or missing
  values.
- Keep legacy reference implementations as test fixtures or in a
  reproducible pinned baseline. Do not compare new code solely against
  itself. Test numeric tolerances and names/types/ordering, and
  distinguish compatibility tests from corrected scientific-definition
  tests.
- No approximate algorithms by default. If an approximation is proposed,
  document its assumptions, error, reproducibility and why it is
  warranted; require explicit approval.
- Validate inputs at the R boundary (finite scalar parameters, vector
  lengths, integer counts, supported options); internal C++ can assume
  explicitly validated inputs. Do not silently discard NA/non-finite
  data or change empty/degenerate results without a policy decision.

## R and C++ implementation

- Use concise, readable R, consistent existing public naming (including
  historical names), explicit package namespaces and roxygen2. Prefer
  base R for small operations and native pipe where compatible with the
  supported R version; do not raise minimum R just for style. Use
  testthat 3e if compatible, or explicitly discuss any R version change.
- Keep the C++ computation core independent of R, Rcpp, lidR and
  external point-cloud objects wherever practical. Prefer standard C++17
  after checking supported toolchains; use const inputs/views and
  reusable per-call state, double precision for accumulators, safe
  indexing and stable numerics. Never mutate caller vectors. Use Rcpp
  only for conversion, validation/error translation and named-list
  output at the boundary.
- One call per metric set where practical. Share filtered vectors,
  moments, sorted order, histograms and spatial occupancy only when
  definitions and parameters match. Individual public functions and sets
  should use the same kernels. Avoid unnecessary copies and allocations;
  do not optimize at the expense of exact results.
- Ensure deterministic, thread-safe kernels (no mutable global state, no
  R API on native worker threads). Start single-threaded; let lidR
  handle existing parallelism; avoid nested oversubscription. Streaming
  or native lasR registration is later work.
- Keep custom R canopy algorithms and arbitrary KDE/texture options
  supported via legacy fallbacks where native equivalence is not
  established. Avoid blanket replacement of already-compiled R/lidR
  primitives without benchmarks.

## Repository layout

| Path | Purpose |
|----|----|
| R/ | Public wrappers, formula shortcuts, current metric implementations and helpers |
| src/ | Planned portable C++ kernels and thin Rcpp bindings |
| tests/testthat/ | Planned unit, compatibility, regression and lidR integration tests |
| benchmarks/ | Planned reproducible benchmarks and methodology |
| man/ | Generated roxygen documentation; do not edit directly |
| vignettes/, README.rmd | User examples and documentation source |
| DESCRIPTION, NAMESPACE, NEWS.md | Package metadata, generated exports and release notes |
| PLAN.md | Roadmap, audit, progress and scientific decisions |
| WORK_JOURNAL.md | Chronological session handoff log |

Do not hand-edit RcppExports.cpp, R/RcppExports.R, NAMESPACE or
man/\*.Rd; regenerate using the appropriate tools. Update
.Rbuildignore/.gitignore for development-only files, generated build
outputs and local benchmark data. Do not commit large LAS/LAZ inputs,
credentials, protected government information or restricted third-party
data; use synthetic or openly redistributable fixtures. Use
repository-relative paths.

## Development and verification

Run commands in the local Positron R session or terminal with the
repository as working directory. Prefer pak for dependencies if
available; do not install system dependencies or change the user’s
environment without permission.

``` r

Rcpp::compileAttributes()  # when bindings change
devtools::document()       # when roxygen or exports change
devtools::load_all()
devtools::test()
devtools::check()
```

Add targeted tests before porting each metric, including hand-computed
examples and legacy comparisons. Run relevant tests after each change
and full checks before a milestone. Test Linux, Windows and macOS via CI
where feasible; report platform/toolchain failures honestly. Never claim
tests ran when they did not. Benchmarks must report baseline commit,
versions, machine, parameters, repeats, elapsed times, memory
methodology and numerical equivalence; distinguish function-level from
full pipeline timings. Do not report forecast speedups as measured.

## Work journal and handoff

At the start of each substantive session, read the latest journal entry
and reconcile it with the actual branch and plan. At the end, append a
concise dated entry to WORK_JOURNAL.md (ISO date, append-only; no
rewriting prior entries). Include task/phase, decisions and reasons,
changed files, commands and checks with outcomes, actual benchmark
results if any, unresolved questions/blockers and the concrete next
step. Mark plan checkboxes only when their acceptance criteria are met.
Record any departures from the plan and changes requiring user review.
If work stops mid-task, leave a useful handoff rather than claiming
completion. Do not log confidential data or secrets. Report exact files
changed and tests run in the final response.
