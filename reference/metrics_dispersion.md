# Height dispersion and vertical complexity

Summarize height spread and the distribution of returns among vertical
layers.

## Usage

``` r
metrics_dispersion(z, dz = 1, zmin = NA, zmax = NA)

.metrics_dispersion
```

## Format

An object of class `formula` of length 2.

## Arguments

- z:

  Numeric point heights in metres, typically normalized heights above
  ground.

- dz:

  Layer thickness in metres for entropy and VCI. The default is 1.

- zmin:

  Optional height cutoff in metres. The default, `NA`, uses all heights.
  A supplied cutoff retains only heights strictly greater than `zmin`.

- zmax:

  Upper height limit in metres for VCI. The default, `NA`, omits VCI.

## Value

A named list with interquartile range (`ziqr`), mean absolute deviation
around the mean (`zMADmean`), and unscaled median absolute deviation
around the median (`zMADmedian`), all in metres. It also contains the
dimensionless canopy relief ratio (`CRR`), normalized entropy
(`zentropy`) and, when requested, vertical complexity index (`VCI`).

## Details

The canopy relief ratio is (mean - minimum) / (maximum - minimum).
Entropy and VCI use strictly positive heights. Entropy derives its upper
limit from the data and VCI uses `zmax`. Empty selections give missing
values. A constant height makes the relief ratio undefined.

## References

[`entropy`](https://rdrr.io/pkg/lidR/man/nstdmetrics.html) and
[`VCI`](https://rdrr.io/pkg/lidR/man/nstdmetrics.html) describe the
profile definitions and references.

## See also

Use `.metrics_dispersion` as a lidR formula with default arguments.

## Examples

``` r
metrics_dispersion(c(-1, 0, 1, 2, 3, 5), dz = 1, zmax = 6)
#> $ziqr
#> [1] 2.5
#> 
#> $zMADmean
#> [1] 1.666667
#> 
#> $zMADmedian
#> [1] 1.5
#> 
#> $CRR
#> [1] 0.4444444
#> 
#> $zentropy
#> [1] 0.6826062
#> 
#> $VCI
#> [1] 0.7737056
#> 
```
