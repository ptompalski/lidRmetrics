
<!-- README.md is generated from README.Rmd. Please edit that file -->

# lidRmetrics

[![R CMD
check](https://github.com/ptompalski/lidRmetrics/actions/workflows/R-CMD-check.yaml/badge.svg?branch=main)](https://github.com/ptompalski/lidRmetrics/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/ptompalski/lidRmetrics/branch/main/graph/badge.svg)](https://app.codecov.io/gh/ptompalski/lidRmetrics?branch=main)

Additional point cloud metrics for use with \*\_metric functions in the
[`lidR`](https://github.com/r-lidar/lidR) package.

The package serves as a companion to the `lidR` package and offers a
variety of functions for calculating different types of point cloud
metrics. These include `metrics_basic()` for basic information about the
point cloud, `metrics_percentiles()` for height percentiles,
`metrics_percabove()` and `metrics_dispersion()` for characterizing the
vertical structure. Additionally, `metrics_echo()` and `metrics_echo2()`
provide information on the number and proportion of different return
types, while `metrics_interval()` calculates the percentage of points by
horizontal layers. More complex metrics such as `metrics_kde` and
`metrics_voxels()` are also included. A comprehensive list of metrics
and their corresponding functions can be found in the table below.

These individual functions serve as building blocks that can be combined
to create various sets of metrics. The package includes three examples
of such metric sets.

## Installation

You can install the most recent version of the package by executing the
code below:

``` r
install.packages("pak") # If not already installed
pak::pak("ptompalski/lidRmetrics")
library(lidRmetrics)
```

lidRmetrics requires R 4.2.0 or newer. Install `Lmoments` to use the
three bundled metric sets and `geometry` for rumple, including set 3.
`metrics_texture()` uses `ForestTools`.

## Example usage

All of the functions in `lidRmetrics` are designed to be used with one
of the \*\_metrics functions in the `lidR` package
(e.g. `pixel_metrics()`).

For example:

``` r
library(lidR)
library(lidRmetrics)

LASfile <- system.file("extdata", "Megaplot.laz", package="lidR")
las <- readLAS(LASfile, select = "*", filter = "-keep_random_fraction 0.5")

# you can run any metrics_* function with cloud_metrics()
m1 <- cloud_metrics(las, ~metrics_basic(Z))

# or you can run one of the metric sets in pixel_metrics()
m2 <- pixel_metrics(las, ~metrics_set2(Z, ReturnNumber, NumberOfReturns), res = 20)

# each metrics_* function has a convenient shortcut to run it with default parameters: 
m3 <- pixel_metrics(las, .metrics_set3, res = 20)
```

Please take a look at the
[vignette](https://ptompalski.github.io/lidRmetrics/articles/Custom_metric_sets.html)
to learn more about creating customized metric sets.

## Citation

To cite `lidRmetrics`, use:

``` r
citation("lidRmetrics")
```

Tompalski, P. (2026). *lidRmetrics: Additional metric functions for the
lidR package*. R package version 0.2.0.
<https://github.com/ptompalski/lidRmetrics>

## List of metrics

> **Important:** Is there a specific metric that you feel is **missing**
> from the package? If you have any suggestions or know of a metric
> you’d like to see included, please let me know! You can submit an
> issue or create a pull request on the repository.

#### Simple descriptive statistics - `metrics_basic()`

- `n` - total number of returns
- `zmin`, `zmax`, `zmean`, `zvar`, `zsd`, `zcv`, `zskew`, `zkurt` -
  minimum, maximum, mean, sample variance, sample standard deviation,
  coefficient of variation in percent, skewness and kurtosis

#### Height percentiles - `metrics_percentiles()`

- `zq1`
- `zq5`
- `zq10`
- `…`,
- `zq90`,
- `zq95`,
- `zq99`

#### Proportion of returns above threshold height - `metrics_percabove()`

Proportion of returns above a user-defined threshold. By default,
percent of returns above mean elevation, above 2 and 5 m are calculated.

- `pzabovemean`
- `pzabove2`
- `pzabove5`
- `pzabove*`

#### Vertical structure - `metrics_dispersion()`

- `ziqr` - interquartile distance
- `zMADmean`, `zMADmedian` - mean absolute deviation from the mean and
  unscaled median absolute deviation from the median
- `CRR` - canopy relief ratio ((mean - min) / (max – min))
- `zentropy`, `VCI` - normalized Shannon diversity index, Vertical
  Complexity Index

**Reference:** van Ewijk, K. Y., Treitz, P. M., & Scott, N. A. (2011).
Characterizing forest succession in Central Ontario using lidar-derived
indices. *Photogrammetric Engineering & Remote Sensing*, *77*(3),
261–269. <https://doi.org/10.14358/PERS.77.3.261>

#### Cumulative point density - `metrics_canopydensity()`

Divide the retained height range into equal-width intervals. With the
default 10 intervals, `zpcum3` reports the cumulative percentage in the
first three bins. The minimum-height returns are excluded from the
counts and denominator. The topmost cumulative value is omitted.

- `zpcum1`
- `zpcum2`
- `...`,
- `zpcum8`
- `zpcum9`

**Reference:** Woods, M., Lim, K., & Treitz, P. (2008). Predicting
forest stand variables from LiDAR data in the Great Lakes – St. Lawrence
forest of Ontario. *The Forestry Chronicle*, *84*(6), 827–839.
<https://doi.org/10.5558/tfc84827-6>

#### L-moments metrics - `metrics_Lmoments()`

- `L1`, `L2`, `L3`, `L4` - 1st, 2nd, 3rd, and 4th L-moment
- `Lskew` - L-moment skewness
- `Lkurt` - L-moment kurtosis
- `Lcoefvar` - L-moment coefficient of variation

#### Metrics based on leaf area density - `metrics_lad()`

`lad_max`, `lad_mean`, `lad_cv`, `lad_min`, `lad_sum`

#### Interval metrics - `metrics_interval()`

The default breaks are 0, 0.15, 2, 5, 10, 20, and 30 metres. Outputs are
percentages. By default, each bin includes its lower boundary.

- `pz_below_0` - percentage of returns below 0 m
- `pz_0-0.15` - percentage of returns from 0 m up to 0.15 m
- `pz_0.15-2`
- `pz_2-5`
- `pz_5-10`
- `pz_10-20`
- `pz_20-30`
- `pz_above_30` - percentage of returns at or above 30 m

#### Number and proportion of returns by echo types - `metrics_echo()`

- `n_first`, `n_intermediate`, `n_last`, `n_single`, `n_multiple` -
  Number of returns by echo types (First, Intermediate, Last; and
  Single, Multiple)
- `p_first`, `p_intermidiate`, `p_last`, `p_single`, `p_multiple` -
  Proportion of returns by echo types (First, Intermediate, Last; and
  Single, Multiple)
- `ratio_last_first`, `ratio_intermediate_first`,
  `ratio_multiple_single` - Ratios of return counts

#### Number of points by return number - `metrics_echo2()`

- `n_return_1` - total number of 1st returns
- `n_return_2` - total number of 2nd returns
- `n_return_*` - total number of \* returns

#### A wrapper function for the rumple metric - `metrics_rumple()`

A wrapper of the `lidR::rumple_index()` function that allows to
calculate rumple index without the need for CHM, and can be used
directly in the e.g. `pixel_metrics` function. The function combines the
two required steps, i.e. creating a surface model, and calculating
rumple index, into one. Top surface is created using highest points
within each pixel.

- `rumple`

#### Metrics calculated using voxels - `metrics_voxels()`

Generate voxels from the point cloud and summarize occupied cells. A
supplied `zmin` cutoff applies to rounded voxel heights.

- `vn` - number of occupied voxels
- `vFRall`, `vFRcanopy` - filled ratio; FRall - a ratio between the
  number of filled voxels and all voxels located in the maximum extent
  of the point cloud. In case of FRcanopy empty voxels above the canopy
  are excluded in the calculations.
- `vzrumple` - vertical rumple
- `vzsd`, `vzcv` - standard deviation and coefficient of variation of
  the scaled vertical histogram counts
- `OpenGapSpace`, `ClosedGapSpace`, `Euphotic`, `Oligophotic` - Canopy
  volume classes based on Lefsky et al. (1999)

**Reference:** Lefsky, M. A., Cohen, W. B., Acker, S. A., Parker, G. G.,
Spies, T. A., & Harding, D. (1999). Lidar remote sensing of the canopy
structure and biophysical properties of Douglas-fir western hemlock
forests. *Remote Sensing of Environment*, *70*(3), 339–361.
<https://doi.org/10.1016/S0034-4257(99)00052-8>

#### Metrics based on kernel density estimation - `metrics_kde()`

Kernel density estimation (KDE) applied to the distribution of point
cloud elevation (Z). KDE allows to create a probability density function
(using a Guassian kernel). The density function is then used to detect
peaks (function maxima), and attributes of those maxima. Based on
similar metric available in Fusion (see references), with significant
differences in the list of output statistics as well as the default
bandwidth used when estimating kernel density.

- `kde_peaks_count` - number of detected distribution maxima (peaks)
- `kde_peak1_elev` - elevation (height) corresponding to the 1st peak
- `kde_peak2_elev` - elevation (height) corresponding to the 2nd peak
- `…`
- `kde_peak1_value` - kernel density value at 1st peak
- `kde_peak2_value` - kernel density value at 2nd peak
- `…`
- `kde_peak1_diff` - distance (height difference) between peaks 1 and 2
- `kde_peak2_diff` - distance (height difference) between peaks 2 and 3
- `…`

**Reference:** McGaughey, R. J. (2021). *FUSION/LDV: Software for LIDAR
data analysis and visualization*. USDA Forest Service, Pacific Northwest
Research Station.
<http://forsys.cfr.washington.edu/software/fusion/FUSION_manual.pdf>

#### Height of median energy - `metrics_HOME()`

- `HOME` - calculations based on LAStools’ implementation of the HOME
  metric.

**Reference:** rapidlasso GmbH. *lascanopy README*. LAStools.
<https://github.com/LAStools/LAStools/blob/master/bin/lascanopy_README.md>

#### GLCM (Grey-Level Co-Occurence Matrix) metrics of a canopy height model (CHM) - `metrics_texture()`

With the supported ForestTools 1.0.3 defaults, outputs include
`glcm_contrast`, `glcm_dissimilarity`, `glcm_homogeneity`, `glcm_ASM`,
`glcm_entropy`, `glcm_mean`, `glcm_variance` and `glcm_correlation`.
Custom ForestTools options determine the output statistics.

Requires the
[ForestTools](https://github.com/andrew-plowright/ForestTools) package.
The GLCM statistics are calculated with `ForestTools::glcm()` (see its
help page for details).

## Benchmarking

Processing time varies between functions, depending on the calculations
involved. The figures below show the median of seven
`lidR::pixel_metrics()` calls on 20 m cells of the `Megaplot.laz`
dataset from `lidR` (81,590 points) with default parameters. Each
function is timed in the current C++ implementation and in the original
R implementation (lidRmetrics 0.1.5). Both builds return the same metric
values. The timings come from one Linux workstation (Intel Xeon Gold
5218, R 4.6.1, one lidR thread) and indicate relative processing time
only. The [benchmark guide](benchmarks/README.md#readme-figures)
describes how to reproduce them.

The figure below presents the processing time for each `metrics_*`
function. Labels show the speedup of the C++ implementation.

![](man/figures/benchmark-metrics-1.svg)<!-- -->

The figure below presents the processing time for each metric set.

![](man/figures/benchmark-sets-1.svg)<!-- -->

<!-- ```{r, echo=F, message=FALSE} -->
<!-- library(readxl) -->
<!-- library(knitr) -->
<!-- library(tidyverse) -->
<!-- # rmarkdown::pandoc_options(to = "md",args = "-all_symbols_escapable") -->
<!-- mtrxs <- readxl::read_excel("list_of_metrics.xlsx") -->
<!-- # names(mtrxs)[3] <- knitr::inline_expr("metrics_* function") -->
<!-- # mtrxs <- mtrxs %>% mutate(`Metrics name` = paste0("`",`Metrics name`,"`")) -->
<!-- options(knitr.kable.NA = '') -->
<!-- # kable(mtrxs, format = "html") #promissing -->
<!-- # pander::pander(mtrxs, split.tables=Inf, split.cells = c(10, 25, 15, 40), -->
<!-- #                          style="rmarkdown", missing="") -->
<!-- # html_table_width <- function(kable_output, width){ -->
<!-- #   width_html <- paste0(paste0('<col width="', width, '">'), collapse = "\n") -->
<!-- #   sub('<table>', paste0('<table class="table">\n', width_html), kable_output) -->
<!-- # } -->
<!-- #  -->
<!-- # html_table_width <- function(kable_output, width){ -->
<!-- #   width_html <- paste0(paste0('<col width="', width, '">'), collapse = "\n") -->
<!-- #   sub("<table>", paste0("<table>\n", width_html), kable_output) -->
<!-- # } -->
<!-- kable_out <- knitr::kable(mtrxs, "html")  -->
<!-- readr::write_file(kable_out, "kable_out.html") -->
<!-- ``` -->
<!-- ```{r, echo=FALSE} -->
<!-- htmltools::includeHTML("kable_out.html") -->
<!-- ``` -->
