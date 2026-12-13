# Peaks of the height kernel density estimate

Estimate the density of retained heights and detect local maxima on the
resulting grid.

## Usage

``` r
metrics_kde(z, bw = 2, zmin = NA, npeaks = 4, ...)

.metrics_kde
```

## Format

An object of class `formula` of length 2.

## Arguments

- z:

  Numeric point heights in metres, typically normalized heights above
  ground.

- bw:

  Numeric bandwidth in metres. The default is 2.

- zmin:

  Optional height cutoff in metres. The default, `NA`, uses all heights.
  A supplied cutoff retains only heights strictly greater than `zmin`.

- npeaks:

  Maximum number of peaks to report. The default is 4.

- ...:

  Additional arguments passed to
  [`density`](https://rdrr.io/r/stats/density.html), which uses a
  Gaussian kernel by default.

## Value

A named list with the total number of detected peaks
(`kde_peaks_count`), reported peak heights in metres (`kde_peak*_elev`),
density values (`kde_peak*_value`), and adjacent height differences in
metres (`kde_peak*_diff`). Unused slots have missing values. The count
and all slots are missing for at most two heights. A density curve with
no detected peaks has a zero count.

## Details

When more peaks are detected than requested, the strongest peaks are
retained. Reported peaks are ordered from highest to lowest elevation.
Changes in the signs of successive grid differences determine peaks, so
both edges of a flat maximum can be reported.

## References

McGaughey, R. J. (2021). FUSION/LDV: Software for LIDAR Data Analysis
and Visualization.
<http://forsys.cfr.washington.edu/software/fusion/FUSION_manual.pdf>.
See also [`density`](https://rdrr.io/r/stats/density.html) for the
density estimator.

## See also

Use `.metrics_kde` as a lidR formula with default arguments.

## Examples

``` r
metrics_kde(c(1, 1.1, 1.2, 5.2, 5.3, 5.4), bw = 0.5, npeaks = 2)
#> $kde_peaks_count
#> [1] 2
#> 
#> $kde_peak1_elev
#> [1] 5.307045
#> 
#> $kde_peak2_elev
#> [1] 1.092955
#> 
#> $kde_peak1_value
#> [1] 0.3935597
#> 
#> $kde_peak2_value
#> [1] 0.3935597
#> 
#> $kde_peak1_diff
#> [1] 4.21409
#> 
```
