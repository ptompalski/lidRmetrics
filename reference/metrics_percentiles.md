# Height percentiles

Calculate the 1st, every fifth from the 5th to the 95th, and the 99th
percentiles of the retained heights.

## Usage

``` r
metrics_percentiles(z, zmin = NA)

.metrics_percentiles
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

A named list of heights in metres, in percentile order from `zq1` to
`zq99`. An empty selection yields missing values. Missing heights can
cause the quantile calculation to fail.

## References

R's [`quantile`](https://rdrr.io/r/stats/quantile.html), using its type
7 interpolation.

## See also

Use `.metrics_percentiles` as a lidR formula with default arguments.

## Examples

``` r
metrics_percentiles(c(0, 1, 2, 3, 4), zmin = 0)
#> $zq1
#> [1] 1.03
#> 
#> $zq5
#> [1] 1.15
#> 
#> $zq10
#> [1] 1.3
#> 
#> $zq15
#> [1] 1.45
#> 
#> $zq20
#> [1] 1.6
#> 
#> $zq25
#> [1] 1.75
#> 
#> $zq30
#> [1] 1.9
#> 
#> $zq35
#> [1] 2.05
#> 
#> $zq40
#> [1] 2.2
#> 
#> $zq45
#> [1] 2.35
#> 
#> $zq50
#> [1] 2.5
#> 
#> $zq55
#> [1] 2.65
#> 
#> $zq60
#> [1] 2.8
#> 
#> $zq65
#> [1] 2.95
#> 
#> $zq70
#> [1] 3.1
#> 
#> $zq75
#> [1] 3.25
#> 
#> $zq80
#> [1] 3.4
#> 
#> $zq85
#> [1] 3.55
#> 
#> $zq90
#> [1] 3.7
#> 
#> $zq95
#> [1] 3.85
#> 
#> $zq99
#> [1] 3.97
#> 
```
