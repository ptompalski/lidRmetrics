# Basic height statistics

Summarize the vertical distribution of a point cloud.

## Usage

``` r
metrics_basic(z, zmin = NA)

.metrics_basic
```

## Format

An object of class `formula` of length 2.

## Arguments

- z:

  Numeric point heights in metres, typically normalized heights above
  ground.

- zmin:

  Optional height cutoff in metres. The default, `NA`, uses all heights.
  A supplied cutoff retains only heights strictly greater than `zmin`.

## Value

A named list with the point count (`n`), maximum, minimum and mean
height in metres (`zmax`, `zmin`, `zmean`), sample variance in squared
metres (`zvar`), sample standard deviation in metres (`zsd`),
coefficient of variation in percent (`zcv`), and dimensionless skewness
and kurtosis (`zskew`, `zkurt`). Skewness and kurtosis use population
central moments. Kurtosis is reported without subtracting three. An
empty selection yields missing values. Undefined ratios can be `NaN` or
infinite.

## References

R implementations of [`var`](https://rdrr.io/r/stats/cor.html) and
[`sd`](https://rdrr.io/r/stats/sd.html).

## See also

Use `.metrics_basic` as a lidR formula with default arguments.

## Examples

``` r
metrics_basic(c(0, 1, 3, 5), zmin = 1)
#> $n
#> [1] 2
#> 
#> $zmax
#> [1] 5
#> 
#> $zmin
#> [1] 3
#> 
#> $zmean
#> [1] 4
#> 
#> $zvar
#> [1] 2
#> 
#> $zsd
#> [1] 1.414214
#> 
#> $zcv
#> [1] 35.35534
#> 
#> $zskew
#> [1] 0
#> 
#> $zkurt
#> [1] 1
#> 

las <- lidR::readLAS(system.file("extdata", "Megaplot.laz", package = "lidR"))
#> 
                                                                                

lidR::cloud_metrics(las, .metrics_basic)
#> $n
#> [1] 81590
#> 
#> $zmax
#> [1] 29.97
#> 
#> $zmin
#> [1] 0
#> 
#> $zmean
#> [1] 13.27202
#> 
#> $zvar
#> [1] 55.57354
#> 
#> $zsd
#> [1] 7.454766
#> 
#> $zcv
#> [1] 56.16904
#> 
#> $zskew
#> [1] -0.4756913
#> 
#> $zkurt
#> [1] 2.084898
#> 
if (requireNamespace("sf", quietly = TRUE)) {
  plots <- sf::st_read(system.file("extdata", "efi_plot.shp", package = "lidR"),
                       quiet = TRUE)
  lidR::plot_metrics(las, ~metrics_basic(Z, zmin = 2), plots, radius = 11.28)
}
#> Simple feature collection with 5 features and 11 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: 684838.9 ymin: 5017796 xmax: 684976.6 ymax: 5017958
#> Projected CRS: NAD83 / UTM zone 17N
#>   IDPEP       VOI   n  zmax zmin    zmean     zvar      zsd      zcv      zskew
#> 1 PEPQ1 14.157140 496 26.61 2.04 17.60669 24.29486 4.928982 27.99493 -1.1670367
#> 2 PEPQ2 12.720584 529 25.26 3.14 17.50399 22.88894 4.784239 27.33228 -0.8129173
#> 3 PEPQ3 11.396656 762 26.18 2.29 16.77350 34.43296 5.867961 34.98351 -0.6201586
#> 4 PEPQ4 11.597471 637 25.56 2.93 14.30066 27.57194 5.250899 36.71788  0.1418659
#> 5 PEPQ5  8.263425 340 22.45 2.04 10.46047 24.12615 4.911837 46.95618  0.2976386
#>      zkurt                 geometry
#> 1 4.366541 POINT (684976.6 5017821)
#> 2 2.752608 POINT (684923.9 5017958)
#> 3 2.308213 POINT (684838.9 5017942)
#> 4 2.221273   POINT (684855 5017891)
#> 5 2.303097   POINT (684944 5017796)
```
