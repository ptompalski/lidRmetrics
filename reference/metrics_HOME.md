# Height of median energy (HOME)

Estimate the discrete-return analogue of the full-waveform height of
median energy.

## Usage

``` r
metrics_HOME(z, i, zmin = NA)

.metrics_HOME
```

## Format

An object of class `formula` of length 2.

## Arguments

- z:

  Numeric point heights in metres, typically normalized heights above
  ground.

- i:

  Numeric intensity for each height, in the input sensor's intensity
  units.

- zmin:

  Optional height cutoff in metres. The default, `NA`, uses all heights.
  A supplied cutoff retains only heights strictly greater than `zmin`.

## Value

A list with `HOME`, a selected height in metres. An empty selection
yields a zero-length height vector.

## Details

The function compares inclusive intensity sums from the bottom and the
top and selects the height with the smallest absolute difference. Search
proceeds in descending height order, preserving input order within tied
heights. The first minimum wins.

## References

Drake, J. B. et al. (2002). Estimation of tropical forest structural
characteristics using large-footprint lidar. Remote Sensing of
Environment, 79, 305–319.
[doi:10.1016/S0034-4257(01)00281-4](https://doi.org/10.1016/S0034-4257%2801%2900281-4)
. The discrete-return approach was adapted from LAStools.

## See also

Use `.metrics_HOME` as a lidR formula with default arguments.

## Examples

``` r
metrics_HOME(c(1, 3, 5), c(4, 8, 4))
#> $HOME
#> [1] 3
#> 
```
