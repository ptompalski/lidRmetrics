# Percent of points above height thresholds

Count the retained points strictly above their mean height and above
each requested height threshold.

## Usage

``` r
metrics_percabove(z, threshold = c(2, 5), zmin = NA)

.metrics_percabove
```

## Format

An object of class `formula` of length 2.

## Arguments

- z:

  Numeric point heights in metres, typically normalized heights above
  ground.

- threshold:

  Numeric vector of positive thresholds in metres. The default
  thresholds are 2 and 5 metres.

- zmin:

  Optional height cutoff in metres. The default, `NA`, uses all heights.
  A supplied cutoff retains only heights strictly greater than `zmin`.

## Value

A named list of percentages over the retained points. `pzabovemean` is
followed by one `pzabove<threshold>` per threshold in input order. An
empty selection has a zero denominator and yields `NaN`.

## References

The package's threshold-count definition uses strict greater-than
comparisons, as in lidR's point-count metrics. See
[`stdmetrics`](https://rdrr.io/pkg/lidR/man/stdmetrics.html).

## See also

Use `.metrics_percabove` as a lidR formula with default arguments.

## Examples

``` r
metrics_percabove(c(0, 2, 3, 5, 8), threshold = c(2, 5))
#> $pzabovemean
#> [1] 40
#> 
#> $pzabove2
#> [1] 60
#> 
#> $pzabove5
#> [1] 20
#> 
```
