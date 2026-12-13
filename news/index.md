# Changelog

## lidRmetrics 0.2.0

### Faster metric calculations with a C++ core

Most metric calculations now run in C++17. The functions, arguments,
defaults and output names are unchanged, so existing scripts work
without changes.

- **Speed.** In
  [`lidR::pixel_metrics()`](https://rdrr.io/pkg/lidR/man/aggregate.html)
  at 20 m resolution on three real 1 km² ALS tiles with 1.2 M to 65 M
  points,
  [`metrics_set3()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_sets.md)
  ran 12–34 times faster than lidRmetrics 0.1.5. For example, the 65
  M-point tile took 32 s instead of 398 s.
  [`metrics_voxels()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_voxels.md)
  ran 25–337 times faster, and
  [`metrics_set1()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_sets.md)
  and
  [`metrics_set2()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_sets.md)
  about 3–7 times faster. Most single metrics now take little more than
  the time lidR needs to group points into cells. See the [tile
  benchmark](https://ptompalski.github.io/lidRmetrics/news/benchmarks/TILES.md)
  and the [Megaplot benchmark
  chart](https://ptompalski.github.io/lidRmetrics/news/benchmarks/megaplot-processing-times.svg).
- **Same results.** The metric definitions are unchanged and the new
  code returns the same values as before. On the benchmark tiles, all
  outputs had the same names and dimensions, and values differed by at
  most 1.8e-12 (floating-point rounding). The only intended change is
  the
  [`metrics_echo2()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_echo2.md)
  fix described below.
- The sets compute shared quantities, such as sorted heights, once.
  Rumple and texture use native code for supported inputs and keep the
  lidR and ForestTools paths for other configurations. The canopy and
  rumple optimizations support lidR 4.3.3 and 4.3.4.

### Other changes

- Raised the minimum supported R version to 4.2.0.
- Replaced internal pipes with base R `|>` and removed the `%>%`
  re-export and direct magrittr dependency. Scripts that use `%>%`
  through lidRmetrics can switch to `|>` or load magrittr explicitly.
- Fixed
  [`metrics_echo2()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_echo2.md)
  and its outputs in
  [`metrics_set2()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_sets.md)
  and
  [`metrics_set3()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_sets.md)
  to label counts by actual return number. If only first and third
  returns occur, the third-return count now appears under `n_return_3`,
  and `n_return_2` remains `NA`. This affects previously calculated
  metrics for point clouds or cells with gaps in their returns.
  Recompute those metrics or retain the original package version when
  applying models fitted to the historical labels.
- Updated metric help with output units, threshold and edge-case rules,
  method references and runnable examples.

## lidRmetrics 0.1.4

- fixed a bug in
  [`metrics_lefsky()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_lefsky.md)
  that caused empty voxels to be classified as “Oligophotic” (#25)

## lidRmetrics 0.1.3

- fixed a bug in
  [`metrics_set3()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_sets.md)

## lidRmetrics 0.1.2

#### Breaking changes

- changes in
  [`metrics_set2()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_sets.md)
  and
  [`metrics_set3()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_sets.md).
  [`metrics_set2()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_sets.md)
  now consists of all metrics that are calculated based on the `Z`,
  `ReturnNumber` and `NumberOfReturn` attributes. Metrics that require
  more time consuming computations in 3D space
  ([`metrics_rumple()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_rumple.md),
  [`metrics_voxels()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_voxels.md))
  as well as less common metrics are now moved to
  [`metrics_set3()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_sets.md).

#### Enhancements

- added benchmarking results in `readme.md`

#### Fixes

- Fixed issue with
  [`metrics_echo2()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_echo2.md)
  that caused function fail when the `KeepReturns` was `NULL` (default
  value). Function’s new default value of `KeepReturns` is set to
  `c(1,2,3,4)` (#19).
- Fixed issue in
  [`metrics_texture()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_texture.md).
  Updated to match the most recent changes in the `ForestTool` package
  (#20).

## lidRmetrics 0.1.1

### Changes in version 0.1.1

#### New features

1.  New function
    [`metrics_echo()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_echo.md)
2.  New function
    [`metrics_echo2()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_echo2.md)
3.  A new vignette demonstrating how to create custom metric sets.
4.  General improvements and bug fixes.
5.  Each `metrics_*()` function gained a convenient shortcut version:
    `.metrics_*`

#### Enhancements

1.  Variance (`var`) is now calculated by
    [`metrics_basic()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_basic.md).
    This may potentially break some existing processing routines.
2.  Added several checks for user-provided input. Error messages should
    now be a bit more informative.

#### Fixes

- Examples are now provided for all functions.
- All examples were updated -
  [`lidR::grid_metrics()`](https://rdrr.io/pkg/lidR/man/old_spatial_packages.html)
  function replaced with
  [`lidR::pixel_metrics()`](https://rdrr.io/pkg/lidR/man/aggregate.html)
- Fixed issue with
  [`metrics_voxels()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_voxels.md)
  failing when the `zmin` parameter was used \#3 and \#11
- Fixed issue with warnings being generated when using `metrics_basic`
  \#12
- Fixed issue with warnings being generated when using
  `metrics_dispersion` \#13
- VCI calculations were incorrect. VCI now requires zmax parameter to be
  calculated.
