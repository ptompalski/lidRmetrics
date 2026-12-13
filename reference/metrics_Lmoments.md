# Sample L-moments and ratios

Compute the first four sample L-moments of the retained heights.

## Usage

``` r
metrics_Lmoments(z, zmin = NA)

.metrics_Lmoments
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

A named list with `L1` through `L4` in metres and the dimensionless
ratios `Lskew` (L3/L2), `Lkurt` (L4/L2) and `Lcoefvar` (L2/L1). An empty
selection yields missing values. Other short samples follow
[`Lmoments::Lmoments()`](https://rdrr.io/pkg/Lmoments/man/Lmoments.html)
conventions. Ratios with zero denominators may be non-finite.

## Details

Requires the optional Lmoments package.

## References

Hosking, J. R. M. (1990). L-moments: analysis and estimation of
distributions using linear combinations of order statistics. Journal of
the Royal Statistical Society B, 52, 105–124.
[doi:10.1111/j.2517-6161.1990.tb01775.x](https://doi.org/10.1111/j.2517-6161.1990.tb01775.x)
.

## See also

Use `.metrics_Lmoments` as a lidR formula with default arguments.

## Examples

``` r
if (requireNamespace("Lmoments", quietly = TRUE)) {
  metrics_Lmoments(c(0, 1, 2, 4, 8))
}
#> $L1
#> [1] 3
#> 
#> $L2
#> [1] 1.9
#> 
#> $L3
#> [1] 0.7
#> 
#> $L4
#> [1] 0.4
#> 
#> $Lskew
#> [1] 0.3684211
#> 
#> $Lkurt
#> [1] 0.2105263
#> 
#> $Lcoefvar
#> [1] 0.6333333
#> 
```
