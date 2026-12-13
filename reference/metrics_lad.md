# Leaf area density metrics

Summarize the leaf area density (LAD) profile estimated from point
heights.

## Usage

``` r
metrics_lad(z, zmin = NA, dz = 1, k = 0.5, z0 = 2)

.metrics_lad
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

- dz:

  Layer thickness in metres. The default is 1.

- k:

  Extinction coefficient. The default is 0.5.

- z0:

  Lower limit for the profile in metres. The default is 2.

## Value

A named list containing the minimum, maximum, mean and sum of layer LAD
values (`lad_min`, `lad_max`, `lad_mean`, `lad_sum`) and the coefficient
of variation (`lad_cv`, a fraction). LAD has units of leaf area per unit
volume. The sum adds layer densities directly. Selections with at most
two points yield missing values. With no usable layers, the result
follows the empty or missing profile conventions of the implementation.

## References

[`LAD`](https://rdrr.io/pkg/lidR/man/nstdmetrics.html) describes the
profile, including its extinction coefficient and method references.

## See also

Use `.metrics_lad` as a lidR formula with default arguments.

## Examples

``` r
metrics_lad(c(0, 1, 2, 3, 4, 5, 6))
#> $lad_min
#> [1] 0.3083014
#> 
#> $lad_max
#> [1] 0.5753641
#> 
#> $lad_mean
#> [1] 0.4236489
#> 
#> $lad_cv
#> [1] 0.2736377
#> 
#> $lad_sum
#> [1] 1.694596
#> 
```
