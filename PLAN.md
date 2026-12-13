# lidRmetrics — native C++ / Rcpp refactoring plan

Phase 8 is complete with local Windows verification. The [Phase 8
report](https://ptompalski.github.io/lidRmetrics/benchmarks/PHASE8.md)
records the paired R benchmarks and the [Phase 7
report](https://ptompalski.github.io/lidRmetrics/benchmarks/PHASE7.md)
records the coverage and documentation audit. See the [performance
summary](https://ptompalski.github.io/lidRmetrics/benchmarks/PERFORMANCE.md)
for results across phases. Baseline: main at
aa9f66f957f99b4e938ff874e52936d79e6f3452 (lidRmetrics 0.1.5).
Development branch: dev. Candidate release: 0.2.0 (subject to
compatibility decisions). Read AGENTS.md and WORK_JOURNAL.md before
starting. Work phase by phase; keep main stable.

## 1. Objectives and constraints

- Speed up forest point-cloud metric calculation within the existing
  lidR workflow without changing user-facing calls or scientific results
  by default.
- Reduce repeated calculations, intermediate R allocations, and
  expensive grouping/join operations. Prefer algorithmic improvements
  over mechanical translation.
- Implement reusable portable C++ kernels with a thin Rcpp interface, so
  later lasR integration does not require reimplementing the
  mathematics.
- Preserve named list outputs, argument defaults, formula shortcuts,
  metric sets, units, existing user-defined combinations and
  citation/licence information.
- Establish reproducible correctness tests and benchmarks first. Do not
  change metric definitions, silently introduce approximation, or
  promise speedups before measurement.
- No modifications to lasR in this phase; no release or main merge
  without explicit approval.

## 2. Current state and audit

Source: R/metrics\_\*.R and R/utils.R, R/utils_assert.R, DESCRIPTION,
README.md and README.rmd. The baseline has no tests/ directory, compiled
src/ code, or tracked CSV inputs for the historical benchmark graphs.
README.rmd reads results_benchmark.csv and results_benchmark_sets.csv,
so the existing graphs are not a reproducible benchmark workflow by
themselves.

### Performance issues and proposed solutions

| Metric family | Existing issue | Proposed native approach |
|----|----|----|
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
| rumple | LAS table and header per cell, highest-point decimation, and point-based Delaunay scoring | Select the same highest XYZ points in one C++ pass. Reuse the existing triangulator first and profile triangle-area calculation separately |
| texture | LAS creation, CHM interpolation, GLCM | Initially retain fallback; native CHM/GLCM for supported algorithm/options only after parity testing |

Metric sets repeat validation, height filtering, basic statistics,
sorting and list concatenation. Replace independent calls with a
per-call computation context while preserving individual functions and
custom combinations. Do not share histograms if bin rules differ. Keep
original point ordering available for tie-sensitive algorithms. LAD,
entropy and voxel histograms are not necessarily interchangeable.

### Correctness and maintenance findings (not blanket approval to fix)

| Priority | Finding | Proposed treatment |
|----|----|----|
| High | metrics_set3() does not forward zmin to metrics_rumple() | Confirm expected semantics; legacy test plus explicit bug-fix test |
| Medium | sets pass dz to dispersion, not LAD | Decide whether intended; preserve until confirmed |
| High | metrics_voxels() returns NULL if no occupied voxels | Define stable named output for empty inputs; review NA vs zero |
| High | Voxel zmin is applied after coordinate rounding | Preserve legacy; decide and document if a change is needed |
| High | metrics_voxstructure() computes vzrumple from Euclidean distance between normalized histogram frequencies and height coordinates; may not represent vertical profile length | Verify scientific reference and intended definition; isolate correction and document impact |
| Medium | Lefsky euphotic classification uses `Z >= 0.65 * Zmax` on occupied columns. The code comment describes the upper 65% of the canopy. | Confirm the intended cutoff and orientation against the reference before updating the formula or its explanation |
| Medium | HOME empty input, zero intensity and tied heights | Characterize legacy selection and define approved edge-case policy |
| Medium | echo2 missing return categories are NA; KeepReturns and output order need tests | Decide whether zero counts are preferable; preserve historical output until approved |
| High | The legacy [`metrics_echo2()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_echo2.md) converted table factor levels to numeric codes. For `1, 3, 3`, it reported two third returns as second returns. Zero and negative categories could also shift labels. | Approved and corrected after Phase 3. Use actual return numbers and retain `NA` for absent requested returns. The pinned fixture retains the original behavior |
| Low | echo output p_intermidiate is misspelled | Preserve name for compatibility; discuss alias/deprecation separately |
| High | texture swallows glcm errors and may return empty lists | Define error/NA schema; preserve arbitrary R algorithm fallback |
| Medium | Input validation accepts some length-zero, non-finite, non-positive or non-integer values | Test invalid inputs; tighten with documented compatibility policy |
| Medium | data.table and rlas are referenced directly but absent from DESCRIPTION | Declare while needed or remove actual usages; audit all direct/optional imports |
| Medium | [`metrics_dispersion()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_dispersion.md) and [`metrics_rumple()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_rumple.md) use unqualified lidR functions. Rumple also needs lidR’s optional geometry dependency for triangulation. | Declare geometry for verification. Review namespace cleanup separately so callers can use fully qualified entry points |
| Medium | The pinned namespace exports [`metrics_interval()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_interval.md) and `.metrics_interval`, but the source declared only the shortcut export. Regenerating the namespace would drop the function export. | Restore the missing roxygen tag in Phase 1 to preserve the public API |
| Medium | Interval bins omit non-finite values inside [`hist()`](https://rdrr.io/r/graphics/hist.html), while percentages divide by the full vector length. Histogram fuzz can move near-boundary values into a neighbouring bin. | Preserve the observed totals and bin behaviour until the denominator and missing-data policy is approved |
| Medium | Voxel rounding delegates to lidR’s `roundc()`, which rounds a positive half-step up. Floating-point grid values from [`seq()`](https://rdrr.io/r/base/seq.html) and occupied coordinates can differ at non-binary voxel sizes and large projected offsets. | Reuse lidR rounding and retain the union of occupied and regular grid coordinates. Verify both cases in parity tests |
| High | No automated tests; benchmark input files not tracked | Phase 0 establishes both |
| Low | metrics_echo2 example uses obsolete MaxReturnNumber argument | Fix docs alongside relevant tests |
| Low | Sets omit the argument entry for `KeepReturns`, and the basic example calls `sf` directly | Declare the example dependency in Phase 0. Regenerate documentation in a separate change |

Keep all scientific corrections separate from optimization commits where
practicable. Existing outputs can be flawed; baseline equivalence is not
scientific validation. For any approved fix, record old/new formula,
source or rationale, affected metrics and defaults, compatibility
implications, tests and NEWS.md entry. Never silently correct
established values that users may have used in fitted inventory models.

## 3. Architecture

Public R wrappers and formula shortcuts -\> Rcpp bindings -\> portable
C++ kernels. Core has no R headers or calls, no mutable global state,
and returns plain values/structures. Thin binding validates/converts
input and constructs named R output once per metric or set. Suggested
files (adjust as justified): src/metrics_context.h, basic.cpp,
distribution.cpp, returns.cpp, vertical_profile.cpp, intensity.cpp,
voxels.cpp, surface.cpp, texture.cpp, rcpp_interface.cpp. Separate
headers as needed, avoid needless framework complexity.

A computation context lazily builds only requested intermediate values:
filtered indices/heights, stable moments, sorted heights/paired indices,
parameter-specific bins, return counts, sparse occupancy and canopy
surface. Keep metric-specific filters (notably rounded voxel heights and
legacy rumple), original XYZ, and tie ordering where needed. Preserve
input vectors and use double precision. Avoid R API calls on worker
threads, unsafe static state and nested parallelism.

For HOME, descending accumulation must preserve the input order within
tied heights. Reversing an ascending index would reverse ties. For LAD
and rumple, profile the lidR primitives independently before deciding
which parts warrant native replacement. Set 1’s `dz` is documented for
dispersion; a separate LAD spacing parameter would require an API
decision.

The sparse voxel representation stores occupied rounded XYZ coordinates
and tracks inclusive bounds. It derives the grid size from axis lengths
with widened multiplication and counts the spaces above and below canopy
using column tops. Lefsky and FRcanopy exclude entirely empty columns.
The occupied heights supply the histogram without constructing empty
voxels. A 20 x 20 x 40 m nominal grid has 16,000 cells at 1 m and
1,024,000 at 0.25 m, depending on alignment and extent.

Potential dependency changes: add Rcpp (Imports/LinkingTo, generated
registration), testthat/bench and development tooling as needed. Remove
dplyr, tidyr, lazyeval, glue, data.table, rlas, Lmoments only as usages
disappear. Keep lidR and ForestTools for texture fallback. Check direct
imports and generated files with R CMD check.

## 4. Performance hypotheses and baseline

Historical README SVGs show approximate median pixel_metrics() times on
lidR Megaplot.laz (not newly measured; machine, resolution and raw CSV
not fully documented):

| Individual | Historical seconds | Hypothetical optimization target (kernel/metric level; not guaranteed) |
|----|---:|---:|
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

Historical sets: set1 ~0.82 s, set2 ~1.19 s, set3 ~16.7 s. Aspirational
end-to-end pixel_metrics targets are 2–5x, 3–6x and 5–10x respectively.
Texture is not in set3. These targets are engineering hypotheses, not
benchmark evidence, and include algorithmic changes, not merely
translating R to C++. Basic statistics and Lmoments already use compiled
primitives; individual improvements can be modest. Never infer total
speedup by adding independent benchmark times. Amdahl’s law: total
speedup = 1 / ((1-f) + f/s), where f is the measured fraction improved
and s the kernel speedup.

Historical figures: the original R-only timing figures
(unnamed-chunk-4-1.svg and unnamed-chunk-5-1.svg) were replaced on
2026-12-13 by README figures generated from
benchmarks/megaplot-linux.csv, a paired original R and C++ Megaplot run.
The old SVGs remain in git history.

## 5. Correctness and benchmark design

Build baseline fixtures before code changes. Pin the baseline commit and
record dependency versions; either save legacy code as test-only
reference (including helper functions) or install the baseline in an
isolated library and export expected results, with provenance. Avoid
namespace coupling between the old and new implementation. Use
hand-computed tests independent of the baseline. Cover:

- Valid normal inputs, empty and all-filtered cells, one/two points,
  constant heights, duplicate and tied coordinates/intensity, negative
  and zero heights, invalid returns, missing categories, zero
  denominators, NA/NaN/Inf, mismatched vector lengths,
  non-finite/invalid parameters.
- Heights exactly on threshold, bin/voxel/subpixel boundaries and near
  floating-point fuzz; coordinate offsets, voxel rounding (including
  half ties), all-empty or partly empty columns, sparse and dense
  occupancy.
- Type-7 quantiles, small-sample L-moments, sample vs population
  moments, exact return denominator and percentage scales, KDE
  options/ties and rumple triangulation degeneracies.
- Names, order, types, missing values and lengths; individual functions
  vs sets and formula shortcuts; cloud_metrics and pixel_metrics
  integration including empty raster cells. Test supported custom
  algorithm fallback.
- For finite floating values use documented metric-specific
  absolute/relative tolerances, report worst deviations; counts and
  names should match exactly. Do not hide discrepancies under loose
  tolerances. Test approved bug fixes against independent expected
  values.

Benchmark three levels: raw vector metric calls (including allocation),
pixel_metrics on preloaded clouds (including grouping/output), and full
LAScatalog workflow (I/O, decompression, chunking, output). Use fixed
seeds and same inputs, resolutions and outputs; verify numerical
equivalence before timing; warm up, repeat, report medians and spread,
CPU/thread count, package/R/compiler versions, point counts, OS and
memory method. Use bench for R allocations and an appropriate
process-level tool for peak RSS; R allocation measures do not capture
all C++ allocations. Keep generated outputs ignored or small and
documented. No giant full factorial by default: run representative cases
first, vary factors individually and expand if findings warrant.

| Factor | Suggested values |
|----|----|
| Synthetic densities | 1, 5, 10, 25, 50, 100 pts/m² |
| Pixel resolution (m) | 10, 20, 25, 30, 50 |
| Voxel resolution (m) | 0.25, 0.5, 1, 2 |
| zmin (m) | NA, 0, 2, 5 |
| Datasets | Synthetic multilayer and degenerate clouds, lidR Megaplot.laz, user-provided representative local ALS tiles |
| Metric selection | Individual functions, sets 1–3, texture separately |
| Outputs | Median elapsed time, variability, allocations, peak RAM, equality diagnostics, scaling |

Suggested scripts: benchmarks/benchmark_functions.R,
benchmark_metric_sets.R, benchmark_pixel_metrics.R, benchmark_scaling.R
plus README and reproducible driver; record package versions and
baseline. Use a quick smoke mode and a deliberate full mode; never
require local restricted tiles for CI.

## 6. Phased implementation checklist

### Phase 0 — Establish baseline and safeguards (start here)

Inspect branch, toolchain, package dependencies and current
warnings/check failures. R dependencies for verification live in an
isolated library.

Add testthat framework and a Linux/Windows/macOS CI matrix. Record the
pinned check failure and the Phase 0 Windows check with 205 passing
expectations. Hosted CI results are pending.

Freeze the 20 pinned R source files and verify their Git blob hashes.
Add unit and lidR integration tests, edge-case characterization and the
issue ledger.

Add reproducible vector, pixel and LAScatalog benchmarks. Record the
Windows smoke and full runs, zero numerical differences across 38 full
cases, and process peak memory.

Present proposed scientific fixes and priorities for separate approval.
Preserve the metric implementations. Acceptance: baseline reproducible,
failures explained, references usable, benchmark workflow runs and
results are recorded. Phase 0 is documentation/infrastructure first.

### Phase 1 — Proof of concept

Add generated Rcpp registration and an independent C++17 core. The
package compiled, installed and loaded on Windows with R 4.6.1 and GCC
14.3.0.

Port HOME, basic and voxels, including Lefsky counts and vertical
structure. Preserve their R paths for legacy edge cases. Leave the
optional echo2 port for Phase 3.

Add targeted parity and edge-case cases for each public wrapper and
compare the installed candidate with the pinned R source. All 38
benchmark cases passed.

Compare elapsed time, R allocations and isolated peak working set.
Record medians, variability and numerical differences in the [Phase 1
report](https://ptompalski.github.io/lidRmetrics/benchmarks/PHASE1.md).
Retain the original fixtures. Acceptance: tests pass or documented
approved changes explain differences; measured results support
architecture. Review before proceeding.

The final Windows source archive built and ran 274 passing expectations.
`R CMD check --no-manual --no-examples` reported zero errors, the
existing `KeepReturns` documentation warning and four notes.

The sparse voxel implementation uses the rounded coordinate doubles as
keys. Non-binary steps can give distinct rounded and
[`seq()`](https://rdrr.io/r/base/seq.html) coordinates for the same
nominal grid location. It counts their union and reuses R’s
one-dimensional axis and histogram calculations to retain existing grid
and bin boundaries.

### Phase 2 — Core statistics

Implement reusable height filtering/sorting/moments, percentiles,
L-moments, canopy density, dispersion and percabove; preserve exact
definitions.

Test shared context against each standalone wrapper and benchmark.
Acceptance: individual output parity and performance/memory results; no
repeated unnecessary sorting within shared context.

Phase 2 introduced the shared height context for the first six families
in set 1. LAD, interval, entropy and VCI kept their prior
implementations at that stage. The shared path sorts retained heights
once. R generates canopy breaks and handles L-moment ratios sensitive to
cancellation. The [Phase 2 benchmark
report](https://ptompalski.github.io/lidRmetrics/benchmarks/PHASE2.md)
covers all 43 workloads and the isolated peak working-set comparison.

The Windows source build and vignette rebuild succeeded. The package
check with `--no-manual --no-examples` ran 964 passing expectations and
reported zero errors, the existing `KeepReturns` documentation warning
and four notes.

### Phase 3 — Return and vertical profiles

Implement echo, echo2, interval, LAD, entropy and optional VCI, with
metric-specific parameters and bin semantics.

Audit dependencies used by the remaining paths, update documentation and
tests, and restore example checks in CI. Acceptance: full coverage of
set1 and set2 component metrics and profile edge cases.

The native paths retain the historical echo2 factor positions and
missing counts, interval denominator and histogram fuzz, LAD cumulative
gap fractions, and the distinct open top bins of entropy and VCI. Legacy
R paths cover exceptional inputs. The paired Windows benchmark uses
Phase 2 at `63a8d73`. The Windows source check passed 1,946 expectations
and rebuilt the examples and vignette. It reported zero errors, zero
warnings and four existing notes. Both builds passed all 49 workloads
against the pinned R source. The [paired
benchmark](https://ptompalski.github.io/lidRmetrics/benchmarks/PHASE3.md)
reports vector, pixel and catalog timings, R allocations and isolated
process peak working set.

### Phase 4 — Integrated sets 1 and 2

One native call per set on the supported path. Reuse the height context
and return scan, and allocate one named result list.

Retain API, names, output order and shortcuts. Verify custom lidR
combinations and raster results, and compare 3,600 seeded set calls
against the Phase 3 build.

Benchmark raw functions, pixel_metrics and the catalog workflow against
the original R and post-correction Phase 3 builds. Record the [Phase 4
results](https://ptompalski.github.io/lidRmetrics/benchmarks/PHASE4.md).
Acceptance: parity or approved documented changes; measured set
performance and check results.

Each integrated path constructs one named list from a shared height
context. It reuses sorted heights for profile bins when the point count
exceeds the break count. Set 2 counts both return populations in one
retained-point scan. The standalone LAD defaults, histogram boundary
rules and corrected echo2 labels are preserved. The standalone wrappers
handle exceptional inputs.

The Windows source package built and passed `R CMD check --no-manual`
with 2,045 passing expectations, zero errors or warnings and four
existing notes. All three builds passed the 49-workload benchmark
preflight. At 40,000 points, set 1 went from 4.039 to 2.740 ms and set 2
from 4.373 to 2.545 ms against the post-correction Phase 3 build at
`6599eb0`. The focused catalog runs gave overlapping timing ranges.
Hosted CI and minimum-R verification remain pending.

### Phase 5 — Complete set3

#### Phase 5A — Port rumple to C++

[`metrics_rumple()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_rumple.md)
in Phase 4 built a temporary LAS with a header, selected the highest
original XYZ point in each subcell, and passed the retained points to
[`lidR::rumple_index()`](https://rdrr.io/pkg/lidR/man/nstdmetrics.html).
The numeric method triangulates in XY and divides the sum of 3D triangle
areas by the sum of projected triangle areas. Raster rumple uses a
different area algorithm. [lidR numeric and raster
methods](https://rdrr.io/cran/lidR/src/R/metrics_stdmetrics.R)

A preliminary Phase 4 profile on Megaplot at 20 m with 1 m subcells
measured standalone rumple at 651 ms, KDE at 103 ms, voxels at 78 ms,
and HOME at 23 ms. These are separate raster benchmarks. On a synthetic
20 m plot with 40,000 points and 1 m subcells, LAS construction,
decimation and the rumple score on the retained points took 2.27, 1.67
and 2.31 ms, respectively. At 0.25 m, the score alone took 28.10 ms as
the retained count grew from 400 to 6,384. [Workload and measurement
details](https://ptompalski.github.io/lidRmetrics/WORK_JOURNAL.md)

Profile LAS construction, highest-point selection, XY triangulation and
area accumulation separately. Measure the standalone call and the
contribution in `pixel_metrics()` and set 3 at different densities and
subcell sizes.

Select the same highest original XYZ point per occupied subcell in one
C++ pass after determining the retained extent. Preserve the grid
origin, edge assignment, tie rule and selected-point order. Use compact
storage when there are at most as many cells as input points and sparse
storage otherwise.

Reuse the current numeric triangulation and scoring path. Profiling
found a negligible XYZ matrix construction cost and the highest cost in
triangulation at fine subcells. Retain the Qhull options, triangle
connectivity and area routine.

Compare retained point indices and final results with the pinned
reference. Cover grid boundaries, projected offsets, decimal subcell
sizes, equal maxima, ties in triangulation, gaps, and duplicate,
collinear or insufficient points. Verify standalone filtering, warnings,
missing results and formula shortcuts. Preserve the current set 3 rumple
cutoff behavior pending separate approval.

Benchmark equivalent results in vector and real raster calls and record
wall time, R allocation and process memory. Retain the existing path for
cases where the native implementation cannot reproduce the reference
behavior.

Acceptance requires a C++ point-selection path with equivalent rumple
results, a documented scoring path, and measured performance across the
tested scales.

The selector keeps the first maximum per cell and returns indices in
input order. It derives the effective resolution from the aligned
extent, which matters for decimal steps and projected coordinates.
Finite double vectors use the native selector on lidR 4.3.3 and later.
The original LAS workflow covers other inputs and older lidR releases.
The numeric scorer is shared with the Phase 4 reference.

All 60 benchmark workloads passed. At 1 m subcells, median rumple time
fell from 7.12 to 2.58 ms for 40,000 points and from 748 to 372 ms on
Megaplot. The 0.25 m Megaplot raster allocated 24.92 MB less in R, and
its median isolated peak working set increased from 498.41 to 506.86
MiB. Windows `R CMD check --no-manual` ran 2,092 passing expectations
and reported zero errors and warnings and four existing notes. [Full
profile and paired benchmark
results](https://ptompalski.github.io/lidRmetrics/benchmarks/PHASE5A.md)

##### Rumple triangle-area prototype

Benchmark direct C++ accumulation of 3D and projected areas using the
same Qhull triangles. Check numerical parity against the Phase 5A scorer
on fixed meshes, synthetic vectors and Megaplot before considering
adoption.

The prototype lives in `benchmarks/` and matched the Phase 5A scores.
Megaplot medians fell from 350 to 270 ms at 1 m and 499 to 336 ms at
0.25 m, using the same Qhull triangulation in both paths. Integration is
the first implementation task in Phase 8. [Prototype
results](https://ptompalski.github.io/lidRmetrics/benchmarks/RUMPLE-AREA.md)

#### Phase 5B — Integrate the remaining set 3 components

The `c2e7297` package profile measured default KDE wrapper medians of
0.495 and 0.901 ms at 2,000 and 40,000 points. The corresponding
[`stats::density()`](https://rdrr.io/r/stats/density.html) calls took
0.238 and 0.613 ms, and the peak scan took about 12 µs. Optimize result
assembly while retaining the density estimator.

Profile KDE and optimize its overhead where measured. Preserve
[`stats::density()`](https://rdrr.io/r/stats/density.html) behavior and
options, including fallback where needed.

Integrate the completed rumple path, HOME, voxels and KDE with the set 2
components. Share filters and intermediate data when their rules match.
Preserve output names, types, ordering and shortcuts.

Verify threshold forwarding and test separately approved fixes.
Benchmark the integrated set on vector, raster and catalog workflows
across point densities and voxel sizes.

Acceptance requires verified set 3 output parity and measured set
performance, with fallbacks documented for cases outside the native
paths.

The set 2 calculation prepares one height sort for the distribution
metrics and HOME. KDE uses the same retained heights in input order and
calls [`stats::density()`](https://rdrr.io/r/stats/density.html) with
the original options. Rumple uses all heights and voxels filter rounded
heights. Wrapper composition covers unsupported set inputs. HOME retains
its fallback for unsupported intensity or cumulative sums. KDE retains
legacy reporting for unusual peak counts, non-vector inputs and curves
with zero detected peaks. The candidate matched 400 seeded KDE and 200
seeded set 3 outcomes against Phase 5A.

Both builds passed all 69 benchmark workloads. Focused 40,000-point set
3 medians improved by about 15% in both pairs. The 2,000-point KDE
profile median went from 0.518 to 0.332 ms. Catalog timing varied
between runs, and isolated process peaks differed by at most about 1.2
MiB. Windows `R CMD check --no-manual` passed 2,144 expectations and
reported zero errors and warnings and four existing notes. [Phase 5B
results](https://ptompalski.github.io/lidRmetrics/benchmarks/PHASE5B.md)

A fresh build of `6635fa6` reproduced the Windows check result. All
three set 3 reruns passed comparison with the pinned R reference on a
40,000-point vector, the 20 m Megaplot raster and a catalog with 0.5 m
voxels. The largest absolute difference was `1.81e-13`.

### Phase 6 — Texture

Profile LAS construction, canopy generation, missing-cell replacement
and GLCM separately before selecting native candidates.

Verify a fully occupied default CHM path and a default GLCM path against
the pinned R reference, then measure vector and raster performance.

Preserve arbitrary user-supplied R canopy algorithms and ForestTools
options through documented fallback. Acceptance: native supported cases
verified, fallback tested, limitations documented; not required for set3
completion.

On `6635fa6`, default canopy generation took 12.64–26.72 ms across four
synthetic workloads. The 40,000-point, 1 m case had no empty CHM cells,
but still spent 17.54 ms in canopy generation. GLCM alone took 2.35–4.04
ms.

The native canopy path uses lidR 4.3.3 grid alignment for fully occupied
grids at supported power-of-two resolutions. Grids with gaps use lidR’s
default interpolation. With terra output, ForestTools 1.0.3 and
GLCMTextures 0.6.3, the native GLCM uses the same grey levels and
symmetric vertical pairs on rounded heights. Custom algorithms, options
and unsupported configurations keep the original workflow.

The paired Megaplot median with 1 m CHM cells fell from 3.72 to 2.55 s.
Median peak working set fell from 818.57 to 715.86 MiB. All six profile
workloads and 72 full benchmark workloads passed reference parity.
Windows `R CMD check --no-manual` passed 2,219 expectations with zero
errors and warnings and four existing notes. [Phase 6
results](https://ptompalski.github.io/lidRmetrics/benchmarks/PHASE6.md)

### Phase 7 — Test coverage and documentation

Extend the full test suite to achieve 100% line coverage in both R and
C++ package code. Exercise normal inputs, edge cases, errors, legacy
fallbacks and lidR integration. Record reproducible coverage commands
and per-file results.

Document every function consistently. Describe its purpose, inputs,
defaults, units, outputs and edge-case behaviour. Include a runnable
example and cite the relevant scientific method, algorithm or
implementation source. Use roxygen2 for public R help and source
documentation for internal R and C++ functions. Check formula shortcuts,
metric sets and vignettes against the same definitions.

Run the full suite and `R CMD check` with examples enabled. Verify CI on
Linux, Windows and macOS for the Phase 8 commit.

Verify the new R 4.2.0 minimum with compatible dependencies and Rtools42
in CI.

Review dependencies, confirm GPL-3 notices and attribution, and update
`NEWS.md` with approved behaviour changes and migration implications.
Consolidate the reproducible performance results.

Phase 7 is complete when the full suite passes, the R and C++ coverage
reports each show 100% line coverage, and the documentation review
confirms that every function has a verified example and references.

The Phase 6 baseline (`c1c16eb`) covered 573 of 607 R lines (94.40%) and
923 of 932 C++ lines (99.03%) with covr and GCC on Windows. The Phase 7
working tree covered all 606 R and 932 C++ lines measured by covr. The
opt-in long-vector test covers promotion beyond the R integer count
limit. See the [per-file results and reproduction
commands](https://ptompalski.github.io/lidRmetrics/benchmarks/PHASE7.md).

Windows `R CMD check --no-manual` passed 2,252 expectations, all
examples and the vignette with zero errors, zero warnings and two
existing notes. The Phase 8 commit passed the hosted Linux, Windows and
macOS checks. See Phase 8 below for the run and dependency versions. The
[performance
summary](https://ptompalski.github.io/lidRmetrics/benchmarks/PERFORMANCE.md)
collects the measured results. The Phase 7 smoke run passed all nine
cases.

### Phase 8 — Optimize the existing R workflow

Speed up existing lidRmetrics calls from R. Users keep their current
scripts, including individual metric calls, metric sets, formula
shortcuts and custom `lidR` workflows. Preserve function names, argument
order and defaults, scientific definitions, output names and types, and
compatibility behavior. Keep custom algorithms and supported package
options working.

Choose internal changes based on end-to-end performance. Use C++ where
it delivers a measurable gain and keep efficient R or compiled
dependency code where it preserves behavior at low cost. Use Phase 7
commit `aa55621` as the timing baseline and the pinned R source as the
compatibility reference, with the approved echo2 label correction.

**Inventory and profile.** Measured individual stages and end-to-end R
calls on vectors, `pixel_metrics()` and metric sets, including cold and
warm texture calls, dense and gapped grids, and coarse and fine cells.
Canopy generation and rumple scoring offered the largest measured gains.
[Phase 8
results](https://ptompalski.github.io/lidRmetrics/benchmarks/PHASE8.md)

**Rumple scoring.** Reproduced the area benchmark and integrated the C++
accumulator with the existing Qhull triangles. Verified ties, projected
offsets, degenerate meshes and the legacy set 3 cutoff. Qhull remained
dominant at fine subcells. Retained the existing triangulation to
preserve its connectivity and diagnostics. [Phase 8
results](https://ptompalski.github.io/lidRmetrics/benchmarks/PHASE8.md)

**Texture canopy generation.** Enabled the eligible default path in a
fresh R session. Used native maxima and reused the lidR interpolator for
eligible gapped grids, avoiding intermediate rasters. Verified
alignment, interpolation ties and distance limits, height rounding,
missing cells and GLCM outputs. Kept lidR and ForestTools dispatch for
custom or unsupported cases. [Phase 8
results](https://ptompalski.github.io/lidRmetrics/benchmarks/PHASE8.md)

**Default KDE.** Profiled
[`stats::density()`](https://rdrr.io/r/stats/density.html) and peak
reporting in standalone workloads and measured the complete set 3 call
on the same inputs. Kept the estimator and its options. It already uses
compiled binning and FFT, and the peak scan was small compared with the
complete call. [Phase 8
results](https://ptompalski.github.io/lidRmetrics/benchmarks/PHASE8.md)

**Breaks, rounding and histograms.** Measured callbacks for canopy
density, dispersion, LAD and voxels. Reused the native bin counter for
the voxel profile and kept the existing R sequences and lidR rounding.
Verified non-binary spacing, large projected offsets, half-step ties,
histogram fuzz and the legacy sparse-grid union.

**Verify and benchmark.** Passed the full Windows suite, examples,
vignette and standalone C++17 checks. Both builds passed 72
pinned-reference vector, raster and catalog comparisons. Recorded
elapsed time, variability, R allocations and isolated peak working set.
[Phase 8
results](https://ptompalski.github.io/lidRmetrics/benchmarks/PHASE8.md)

Acceptance requires unchanged R usage and reference parity, tested
fallbacks, and reproducible end-to-end gains for the targeted workloads.
Native reuse and any additional work needed to run without R callbacks
belong to the separate lasR integration phase.

The reproduced triangle-area experiment matched all 200 seeded meshes
and both Megaplot rasters. Qhull remains the dominant rumple stage at
0.25 m. A fresh-session trace confirmed that default texture now reaches
native GLCM. Gap filling reuses lidR’s buffered hull and KNN-IDW on the
original grid centres. Keep
[`stats::density()`](https://rdrr.io/r/stats/density.html) for KDE. Its
binning and FFT are already compiled, and peak scanning accounted for
about 14–24 microseconds on the fine-subcell profiling cases. Keep R’s
break sequences and lidR’s rounding. The candidate uses the shared
histogram kernel for voxel heights on the original grid axes, with R
diagnostics for unsupported bins. Both builds passed all 72 vector,
raster and catalog comparisons. At 1 m, Megaplot texture fell from 2.85
to 0.36 s. At 0.25 m, Megaplot rumple fell from 599 to 391 ms and
texture peak working set fell from 721.50 to 687.36 MiB. Windows
`R CMD check --no-manual` passed 2,304 expectations with zero errors,
zero warnings and two notes. Commit `87889f8` passed [GitHub Actions run
49056900239](https://github.com/ptompalski/lidRmetrics/actions/runs/49056900239)
on Linux, Windows and macOS with lidR 4.3.4. Each job reported 2,254
passing expectations and two skipped tests specific to the lidR 4.3.3
canopy layout. The release follow-up adds lidR 4.3.4 to the verified
versions for native canopy generation and rumple scoring. The
compatibility fallbacks cover other versions.

A Windows covr 4.1.0 run on `87889f8` with lidR 4.3.3 and the regular
test suite measured 649 of 653 R lines and 978 of 982 C++ lines, or
99.51% combined. These totals cover package code under `R/` and `src/`.
The opt-in long-vector test was disabled. The Phase 7 coverage numbers
above describe the earlier source and its opt-in suite. [Phase 8
results](https://ptompalski.github.io/lidRmetrics/benchmarks/PHASE8.md)

The [standalone dumbbell
chart](https://ptompalski.github.io/lidRmetrics/benchmarks/megaplot-processing-times.svg)
covers every public metric and set against the original R package on the
same Megaplot raster workload. [Benchmark
methods](https://ptompalski.github.io/lidRmetrics/benchmarks/README.html#megaplot-processing-time-figure)

#### Phase 8 follow-up — real-tile hotspots

Profiling `pixel_metrics()` on three Ontario ALS tiles (1.2–64.8 M
points) found remaining hotspots. The user approved candidates 1, 2, 3
and 7 from the [real-tile
report](https://ptompalski.github.io/lidRmetrics/benchmarks/TILES.md).
All outputs must stay identical.

**L-moment decline.** Keep the native set when only L-moments decline
and fill those seven values through the existing `Lmoments` path,
instead of recomputing the whole set in R.

**Voxel rounding and axes.** Apply `lidR:::round_any()` and `seq(by =)`
in C++ and replace the per-point tuple sort with dense occupancy or
packed keys. This replaces the Phase 8 choice to keep R rounding and
sequences. The real-tile profile showed them as a leading cost.

**Standalone HOME order.** Sort contiguous (height, index) pairs.
Measured gain was small; exact radix sorting (candidate 4) is the next
option for HOME and the shared set sort.

**Assertion messages.** Deparse argument expressions only on error.

**Verify and benchmark.** Passed the full Linux test suite and a paired
tile rerun against `23385c1` with exact raster parity.

Not approved yet: candidate 4 (exact radix sort), texture gap filling in
C++, KDE in C++ and a Qhull replacement.

### Phase 9 — Future lasR integration (separate scope)

Review then-current lasR architecture and discuss approach with its
maintainer; decide upstream native metric contribution vs external
native registration API.

Reuse portable kernels, support multiple attributes/parameters/outputs
and shared per-cell intermediate results; avoid calling R per pixel.

Assess streaming accumulators for moments, fixed counts/histograms,
sparse voxels; exact order statistics generally need retained height
values or exact distributions. Native batch processing is distinct from
streaming.

Compare lidR+legacy, lidR+Rcpp, lasR+R callbacks, lasR+native kernels
for runtime, peak RAM, numerical agreement and multicore scaling.
Acceptance: separate agreed scope, integration design and measured
tests. At audit time lasR 0.22.0 native metric engine only streamed
count/min/max, batch percentiles sorted separately, no documented public
external registration API was identified; recheck before implementation.
Relevant files:
<https://github.com/r-lidar/lasR/blob/main/src/LASRcore/Metrics.h>,
Metrics.cpp and src/LASRstages/rasterize.cpp.

## 7. Decision log and next action

- Chosen direction: refactor lidRmetrics first with portable C++ and
  Rcpp; lasR integration later.
- Preserve current scientific outputs as default until explicitly
  approved changes.
- Declare R 4.2.0 as the minimum. It aligns with ForestTools 1.0.3 and
  the start of the Windows UCRT toolchain. Keep the latest-R
  three-platform checks and add a Windows job for the exact floor.
- Use base R `|>` in package code and retire the `%>%` re-export with
  the direct magrittr dependency. The frozen reference continues to use
  the original operator via dplyr.
- Phase 0 measured 46.4 ms and 17.3 MB of R allocation for the 1 m voxel
  case, versus 820 ms and 679 MB at 0.25 m on the same inputs. The
  Windows baseline and method are in
  [benchmarks/BASELINE.md](https://ptompalski.github.io/lidRmetrics/benchmarks/BASELINE.md).
- The pinned source lives under `tests/testthat/fixtures/legacy/`. It
  runs independently of the working package and shares the installed
  dependency versions, so dependency upgrades need separate comparison.
  The reference formulas explicitly bind to the fixture because lidR
  4.3.3 deparses formulas before evaluation.
- Windows toolchain verified with R 4.6.1, Rtools45 (GCC 14.3.0), and
  Rcpp 1.1.2. A temporary Rcpp package built in C++17 mode with
  `R CMD INSTALL`, loaded successfully, and returned the expected value.
- Prioritize review of set 3 rumple filtering and stable outputs for
  empty voxel/HOME/texture cases. Verify `vzrumple` against the
  scientific definition before proposing replacement mathematics. Review
  interval denominators, rounded voxel cutoffs, and missing/invalid
  inputs as separate compatibility decisions.
- Phase 1 preserves the pinned exports and uses the existing R paths for
  legacy edge cases. On the measured Windows workloads, the 1 m voxel
  vector call was 136× faster and Megaplot pixel set 3 was 5.08× faster.
  The isolated 0.25 m voxel case reduced peak working set from 614 MiB
  to 440 MiB.
- Phase 2 passed the 43-workload comparison against the pinned R source.
  Compared with Phase 1, set 1 was 2.76× faster for 40,000 vector
  heights and 1.40× faster on Megaplot at 20 m. The 40,000-point call
  allocated 2.37 MB in R, down from 7.00 MB. Hosted CI and minimum-R
  verification remain pending.
- Phase 3 kept the return-label, denominator and profile decisions open.
  Against Phase 2, set 2 was 1.98× faster at 40,000 points and 2.18×
  faster on Megaplot at 20 m. The VCI and catalog timing differences
  were inconclusive. Hosted CI and minimum-R verification remain
  pending.
- After the Phase 3 commit `9f2437d`, approved the echo2 label
  correction for the standalone metric and sets 2 and 3. Counts now
  follow the actual return numbers. Requested absent returns continue to
  report `NA`. The benchmark reference checks these counts independently
  by default.
- Phase 4 integrated sets 1 and 2 and verified their public signatures,
  custom combinations and raster outputs. The [Phase 4
  report](https://ptompalski.github.io/lidRmetrics/benchmarks/PHASE4.md)
  records the comparison with both timing baselines and the focused
  catalog runs.
- Phase 5A completed the rumple selector and retained lidR’s numeric
  scorer. Phase 5B completed the KDE reporting and set 3 integration.
  Review rumple threshold propagation separately before changing its
  outputs.
- Phase 6 accelerated default texture calls and kept lidR canopy
  interpolation and the ForestTools fallback. Phase 7 targets 100% R and
  C++ line coverage and consistent function documentation with examples
  and references. It also covers hosted cross-platform CI and minimum-R
  testing.
- Phase 8 integrated rumple scoring, faster default texture and voxel
  histogram counting. The paired Windows benchmarks used `aa55621`.
  Phase 9 covers direct native reuse in lasR as separate work.
- After the real-tile benchmark, approved four output-preserving
  follow-ups: set-level L-moment delegation, native voxel rounding and
  axes, standalone HOME pair sorting and lazy assertion messages. On the
  36.5 M-point tile, set 3 fell from 29.7 to 22.3 s and voxels from 11.4
  to 6.6 s. All rasters matched the previous build exactly. [Real-tile
  report](https://ptompalski.github.io/lidRmetrics/benchmarks/TILES.md)
