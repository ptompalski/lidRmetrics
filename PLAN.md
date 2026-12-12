# lidRmetrics — native C++ / Rcpp refactoring plan

Status: proposed and ready for implementation; no code changes or new benchmarks yet.
Baseline: main at aa9f66f957f99b4e938ff874e52936d79e6f3452 (lidRmetrics 0.1.5).
Development branch: dev. Candidate release: 0.2.0 (subject to compatibility decisions).
Read AGENTS.md and WORK_JOURNAL.md before starting. Work phase by phase; keep main stable.

## 1. Objectives and constraints

- Speed up forest point-cloud metric calculation within the existing lidR workflow without changing user-facing calls or scientific results by default.
- Reduce repeated calculations, intermediate R allocations, and expensive grouping/join operations. Prefer algorithmic improvements over mechanical translation.
- Implement reusable portable C++ kernels with a thin Rcpp interface, so later lasR integration does not require reimplementing the mathematics.
- Preserve named list outputs, argument defaults, formula shortcuts, metric sets, units, existing user-defined combinations and citation/licence information.
- Establish reproducible correctness tests and benchmarks first. Do not change metric definitions, silently introduce approximation, or promise speedups before measurement.
- No modifications to lasR in this phase; no release or main merge without explicit approval.

## 2. Current state and audit

Source: R/metrics_*.R and R/utils.R, R/utils_assert.R, DESCRIPTION, README.md and README.rmd. The baseline has no tests/ directory, compiled src/ code, or tracked CSV inputs for the historical benchmark graphs. README.rmd reads results_benchmark.csv and results_benchmark_sets.csv, so the existing graphs are not a reproducible benchmark workflow by themselves.

### Performance issues and proposed solutions

| Metric family | Existing issue | Proposed native approach |
|---|---|---|
| basic | Multiple passes, centred vectors and powers | Shared stable mean and central moments; sample variance/SD and population skew/kurt as currently defined |
| percentiles | Quantiles and other order statistics independently calculated | One sorted height vector or suitable selection; R type-7 interpolation; reuse across families |
| percabove | Repeated passes and mean | Fixed threshold counters plus above-mean count; preserve strict comparisons and percent units |
| dispersion | Repeated mean/median, deviation vectors, entropy/VCI through lidR | Shared moments/order statistics; exact median absolute deviation without scaling; definition-specific histograms |
| canopydensity | Binning, list creation and range calculations | Shared min/max; reproduce min exclusion, max inclusion and dynamic break behaviour |
| Lmoments | External package and sorting | Exact sample L-moments and ratios; confirm Lmoments implementation/short-sample behaviour |
| interval | hist() and repeated R object creation | Counters matching hist() including right flag and numerical boundary fuzz |
| echo / echo2 | Filtering, table/merge and list allocation | Return counts in one pass; preserve distinct invalid-return and missing-category rules pending review |
| lad | lidR::LAD, profile allocation and repeated summaries | Exact vertical-profile kernel; match bin alignment, extinction coefficient, z0 and NA/Inf behaviour |
| HOME | Data frame, two sorts and cumulative sums | Stable height/intensity sort once; reproduce two inclusive sums and descending tie selection; reuse order where valid |
| kde | stats::density(), peak detection, sorting | First profile existing compiled implementation; native density grid/kernel/peak selection only if equivalent; retain fallback for unsupported options |
| voxels / lefsky / voxstructure | Dense Cartesian voxel grid, multiple joins and group operations | Sparse integer voxel occupancy, per-column tops, analytical gap counts and occupancy histogram |
| rumple | LAS object and header per pixel, decimation and triangulation | Select highest actual XYZ per subcell directly, match grid origin/ties and triangulation/area convention |
| texture | LAS creation, CHM interpolation, GLCM | Initially retain fallback; native CHM/GLCM for supported algorithm/options only after parity testing |

Metric sets repeat validation, height filtering, basic statistics, sorting and list concatenation. Replace independent calls with a per-call computation context while preserving individual functions and custom combinations. Do not share histograms if bin rules differ. Keep original point ordering available for tie-sensitive algorithms. LAD, entropy and voxel histograms are not necessarily interchangeable.

### Correctness and maintenance findings (not blanket approval to fix)

| Priority | Finding | Proposed treatment |
|---|---|---|
| High | metrics_set3() does not forward zmin to metrics_rumple() | Confirm expected semantics; legacy test plus explicit bug-fix test |
| Medium | sets pass dz to dispersion, not LAD | Decide whether intended; preserve until confirmed |
| High | metrics_voxels() returns NULL if no occupied voxels | Define stable named output for empty inputs; review NA vs zero |
| High | Voxel zmin is applied after coordinate rounding | Preserve legacy; decide and document if a change is needed |
| High | metrics_voxstructure() computes vzrumple from Euclidean distance between normalized histogram frequencies and height coordinates; may not represent vertical profile length | Verify scientific reference and intended definition; isolate correction and document impact |
| Medium | HOME empty input, zero intensity and tied heights | Characterize legacy selection and define approved edge-case policy |
| Medium | echo2 missing return categories are NA; KeepReturns and output order need tests | Decide whether zero counts are preferable; preserve historical output until approved |
| Low | echo output p_intermidiate is misspelled | Preserve name for compatibility; discuss alias/deprecation separately |
| High | texture swallows glcm errors and may return empty lists | Define error/NA schema; preserve arbitrary R algorithm fallback |
| Medium | Input validation accepts some length-zero, non-finite, non-positive or non-integer values | Test invalid inputs; tighten with documented compatibility policy |
| Medium | data.table and rlas are referenced directly but absent from DESCRIPTION | Declare while needed or remove actual usages; audit all direct/optional imports |
| High | No automated tests; benchmark input files not tracked | Phase 0 establishes both |
| Low | metrics_echo2 example uses obsolete MaxReturnNumber argument | Fix docs alongside relevant tests |

Keep all scientific corrections separate from optimization commits where practicable. Existing outputs can be flawed; baseline equivalence is not scientific validation. For any approved fix, record old/new formula, source or rationale, affected metrics and defaults, compatibility implications, tests and NEWS.md entry. Never silently correct established values that users may have used in fitted inventory models.

## 3. Architecture

Public R wrappers and formula shortcuts -> Rcpp bindings -> portable C++ kernels. Core has no R headers or calls, no mutable global state, and returns plain values/structures. Thin binding validates/converts input and constructs named R output once per metric or set. Suggested files (adjust as justified): src/metrics_context.h, basic.cpp, distribution.cpp, returns.cpp, vertical_profile.cpp, intensity.cpp, voxels.cpp, surface.cpp, texture.cpp, rcpp_interface.cpp. Separate headers as needed, avoid needless framework complexity.

A computation context lazily builds only requested intermediate values: filtered indices/heights, stable moments, sorted heights/paired indices, parameter-specific bins, return counts, sparse occupancy and canopy surface. Keep metric-specific filters (notably rounded voxel heights and legacy rumple), original XYZ, and tie ordering where needed. Preserve input vectors and use double precision. Avoid R API calls on worker threads, unsafe static state and nested parallelism.

For a sparse voxel representation, store occupied integer XYZ keys and track inclusive bounds. Derive total grid size from axis counts (guard overflow); derive below-canopy and above-canopy empty counts from column tops and occupied counts, respecting the existing exclusion of entirely empty columns from Lefsky/FRcanopy. Derive the occupancy-by-height histogram without constructing empty voxels, preserving R rounding, hist break rules and edge behaviour. E.g., a 20 x 20 x 40 m nominal grid has 16,000 cells at 1 m and 1,024,000 at 0.25 m, depending on alignment/extent. Benchmark sparse and compact dense representations if appropriate; choose exact and efficient implementations.

Potential dependency changes: add Rcpp (Imports/LinkingTo, generated registration), testthat/bench and development tooling as needed. Remove dplyr, tidyr, lazyeval, glue, data.table, rlas, Lmoments only as usages disappear. Keep lidR initially, ForestTools for texture fallback, and preserve exported %>% if compatibility requires magrittr. Verify R >= 3.5.1 compatibility or explicitly propose a change; do not silently raise it. Check direct imports and generated files with R CMD check.

## 4. Performance hypotheses and baseline

Historical README SVGs show approximate median pixel_metrics() times on lidR Megaplot.laz (not newly measured; machine, resolution and raw CSV not fully documented):

| Individual | Historical seconds | Hypothetical optimization target (kernel/metric level; not guaranteed) |
|---|---:|---:|
| basic | 0.084 | 1.5–4x |
| percentiles | 0.155 | 1–3x |
| percabove | 0.057 | 1.5–3x |
| dispersion | 0.126 | 2–5x |
| canopydensity | 0.100 | 2–5x |
| Lmoments | 0.073 | 1–3x |
| echo | 0.095 | 2–5x |
| echo2 | 0.318 | 5–20x |
| interval | 0.162 | 3–10x |
| LAD | 0.229 | 2–5x |
| KDE | 0.283 | 2–10x |
| HOME | 1.30 | 10–50x |
| voxels (includes Lefsky) | 12.44 | 10–50x |
| rumple | 1.47 | 3–10x |
| texture | 16.08 | 3–15x |

Historical sets: set1 ~0.82 s, set2 ~1.19 s, set3 ~16.7 s. Aspirational end-to-end pixel_metrics targets are 2–5x, 3–6x and 5–10x respectively. Texture is not in set3. These targets are engineering hypotheses, not benchmark evidence, and include algorithmic changes, not merely translating R to C++. Basic statistics and Lmoments already use compiled primitives; individual improvements can be modest. Never infer total speedup by adding independent benchmark times. Amdahl's law: total speedup = 1 / ((1-f) + f/s), where f is the measured fraction improved and s the kernel speedup.

Historical figures: man/figures/unnamed-chunk-4-1.svg and unnamed-chunk-5-1.svg. Preserve them as historical context until reproducible replacements are available.

## 5. Correctness and benchmark design

Build baseline fixtures before code changes. Pin the baseline commit and record dependency versions; either save legacy code as test-only reference (including helper functions) or install the baseline in an isolated library and export expected results, with provenance. Avoid namespace coupling between the old and new implementation. Use hand-computed tests independent of the baseline. Cover:

- Valid normal inputs, empty and all-filtered cells, one/two points, constant heights, duplicate and tied coordinates/intensity, negative and zero heights, invalid returns, missing categories, zero denominators, NA/NaN/Inf, mismatched vector lengths, non-finite/invalid parameters.
- Heights exactly on threshold, bin/voxel/subpixel boundaries and near floating-point fuzz; coordinate offsets, voxel rounding (including half ties), all-empty or partly empty columns, sparse and dense occupancy.
- Type-7 quantiles, small-sample L-moments, sample vs population moments, exact return denominator and percentage scales, KDE options/ties and rumple triangulation degeneracies.
- Names, order, types, missing values and lengths; individual functions vs sets and formula shortcuts; cloud_metrics and pixel_metrics integration including empty raster cells. Test supported custom algorithm fallback.
- For finite floating values use documented metric-specific absolute/relative tolerances, report worst deviations; counts and names should match exactly. Do not hide discrepancies under loose tolerances. Test approved bug fixes against independent expected values.

Benchmark three levels: raw vector metric calls (including allocation), pixel_metrics on preloaded clouds (including grouping/output), and full LAScatalog workflow (I/O, decompression, chunking, output). Use fixed seeds and same inputs, resolutions and outputs; verify numerical equivalence before timing; warm up, repeat, report medians and spread, CPU/thread count, package/R/compiler versions, point counts, OS and memory method. Use bench for R allocations and an appropriate process-level tool for peak RSS; R allocation measures do not capture all C++ allocations. Keep generated outputs ignored or small and documented. No giant full factorial by default: run representative cases first, vary factors individually and expand if findings warrant.

| Factor | Suggested values |
|---|---|
| Synthetic densities | 1, 5, 10, 25, 50, 100 pts/m² |
| Pixel resolution (m) | 10, 20, 25, 30, 50 |
| Voxel resolution (m) | 0.25, 0.5, 1, 2 |
| zmin (m) | NA, 0, 2, 5 |
| Datasets | Synthetic multilayer and degenerate clouds, lidR Megaplot.laz, user-provided representative local ALS tiles |
| Metric selection | Individual functions, sets 1–3, texture separately |
| Outputs | Median elapsed time, variability, allocations, peak RAM, equality diagnostics, scaling |

Suggested scripts: benchmarks/benchmark_functions.R, benchmark_metric_sets.R, benchmark_pixel_metrics.R, benchmark_scaling.R plus README and reproducible driver; record package versions and baseline. Use a quick smoke mode and a deliberate full mode; never require local restricted tiles for CI.

## 6. Phased implementation checklist

### Phase 0 — Establish baseline and safeguards (start here)
- [ ] Inspect branch, toolchain, package dependencies and current warnings/check failures; do not upgrade environment without permission.
- [ ] Add testthat framework and CI (Linux/Windows/macOS where feasible); record baseline package check and tests.
- [ ] Freeze reference outputs/legacy code at pinned commit; add unit and lidR integration tests, edge-case characterization and known-issue ledger.
- [ ] Add reproducible benchmark scripts, run baseline on local machine, record timings/metadata and correctness checks.
- [ ] Present proposed scientific fixes and priorities for approval. Do not modify metric formulas yet.
Acceptance: baseline reproducible, failures explained, references usable, benchmark workflow runs and results are recorded. Phase 0 is documentation/infrastructure first.

### Phase 1 — Proof of concept
- [ ] Add Rcpp binding setup and independent C++ core; check native toolchain and packaging.
- [ ] Port HOME (remove data-frame/two-sort overhead), basic (shared stable moments) and voxels (sparse occupancy including Lefsky and vertical structure); prioritize small independently reviewable changes. Echo2 is a useful additional quick-win port.
- [ ] For each, add parity/edge-case tests before switching public wrapper; run benchmark with baseline.
- [ ] Compare wall time and RAM and document measured speedup and discrepancies. Keep original reference path available for tests.
Acceptance: tests pass or documented approved changes explain differences; measured results support architecture. Review before proceeding.

### Phase 2 — Core statistics
- [ ] Implement reusable height filtering/sorting/moments, percentiles, L-moments, canopy density, dispersion and percabove; preserve exact definitions.
- [ ] Test shared context against each standalone wrapper and benchmark.
Acceptance: individual output parity and performance/memory results; no repeated unnecessary sorting within shared context.

### Phase 3 — Return and vertical profiles
- [ ] Implement echo, echo2 (if not already done), interval, LAD, entropy and optional VCI, with metric-specific parameters and bin semantics.
- [ ] Remove dependencies only when no code path needs them; update docs/tests.
Acceptance: full coverage of set1 and set2 component metrics and profile edge cases.

### Phase 4 — Integrated sets 1 and 2
- [ ] One native call per set; reuse common intermediate data and avoid multiple list allocations.
- [ ] Retain API, names, output order and shortcuts; test public custom combinations and real raster results.
- [ ] Benchmark against baseline raw functions, pixel_metrics and catalog workflow.
Acceptance: parity or approved documented changes; measured set performance and check results.

### Phase 5 — Complete set3
- [ ] Optimize KDE (preserve stats::density behaviour/options or fall back), rumple (exact decimation and triangulation), integrate HOME and voxels.
- [ ] Verify threshold propagation and any approved bug fixes; benchmark point densities and voxel sizes.
Acceptance: all set3 outputs supported and verified, with transparent fallback if native equivalent not yet implemented.

### Phase 6 — Texture
- [ ] Profile canopy generation vs GLCM; implement native CHM and texture for supported algorithms/options only if equivalence demonstrated.
- [ ] Preserve arbitrary user-supplied R canopy algorithms and ForestTools options through documented fallback.
Acceptance: native supported cases verified, fallback tested, limitations documented; not required for set3 completion.

### Phase 7 — Release readiness
- [ ] Full test suite, R CMD check, CI across platforms, package documentation, NEWS.md, dependency cleanup, reproducible performance report.
- [ ] Confirm GPL-3 notices and citation/attribution; document approved behaviour changes and migration implications.
- [ ] Review version bump to 0.2.0 and release/merge only after owner approval.
Acceptance: measured performance and correctness evidence, no unreviewed scientific changes.

### Phase 8 — Future lasR integration (separate scope)
- [ ] Review then-current lasR architecture and discuss approach with its maintainer; decide upstream native metric contribution vs external native registration API.
- [ ] Reuse portable kernels, support multiple attributes/parameters/outputs and shared per-cell intermediate results; avoid calling R per pixel.
- [ ] Assess streaming accumulators for moments, fixed counts/histograms, sparse voxels; exact order statistics generally need retained height values or exact distributions. Native batch processing is distinct from streaming.
- [ ] Compare lidR+legacy, lidR+Rcpp, lasR+R callbacks, lasR+native kernels for runtime, peak RAM, numerical agreement and multicore scaling.
Acceptance: separate agreed scope, integration design and measured tests. At audit time lasR 0.22.0 native metric engine only streamed count/min/max, batch percentiles sorted separately, no documented public external registration API was identified; recheck before implementation. Relevant files: https://github.com/r-lidar/lasR/blob/main/src/LASRcore/Metrics.h, Metrics.cpp and src/LASRstages/rasterize.cpp.

## 7. Decision log and next action

- Chosen direction: refactor lidRmetrics first with portable C++ and Rcpp; lasR integration later.
- Preserve current scientific outputs as default until explicitly approved changes.
- No new performance measurements yet. Historical numbers approximate; targets provisional.
- Open decisions: scientific definition of vzrumple; zmin propagation and rounded filtering; dz in LAD; empty/invalid inputs and missing return categories; supported native KDE/texture options; minimum R/C++ toolchain compatibility.
- Next: Phase 0. Establish tests, baseline benchmark and issue ledger in Positron; update journal and plan with evidence before porting metrics.
