# Cumulative canopy density

Divide the retained height range into equal-width intervals.

## Usage

``` r
metrics_canopydensity(z, interval_count = 10, zmin = NA)

.metrics_canopydensity
```

## Format

An object of class `formula` of length 2.

## Arguments

- z:

  Numeric point heights in metres, typically normalized heights above
  ground.

- interval_count:

  Number of intervals. The default is 10.

- zmin:

  Optional height cutoff in metres. The default, `NA`, uses all heights.
  A supplied cutoff retains only heights strictly greater than `zmin`.

## Value

A named list of cumulative percentages, `zpcum1` through
`zpcum<interval_count - 1>`. An empty selection yields `NA` values. A
constant-height selection yields zeros.

## Details

For non-constant heights, points at the minimum are excluded from both
the counts and denominator. Bins are left-closed. Heights at the maximum
contribute to the denominator.

## References

Woods, M., Lim, K. and Treitz, P. (2008). Predicting forest stand
variables from LiDAR data in the Great Lakes - St. Lawrence forest of
Ontario. The Forestry Chronicle, 84, 827–839.
[doi:10.5558/tfc84827-6](https://doi.org/10.5558/tfc84827-6) .

## See also

Use `.metrics_canopydensity` as a lidR formula with default arguments.

## Examples

``` r
metrics_canopydensity(c(0, 1, 2, 3, 4), interval_count = 2)
#> $zpcum1
#> [1] 33.33333
#> 
```
