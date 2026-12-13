# Counts by return number

Tabulate points by their actual return position within the pulse.

## Usage

``` r
metrics_echo2(ReturnNumber, KeepReturns = c(1, 2, 3, 4), z = NULL, zmin = NA)

.metrics_echo2
```

## Format

An object of class `formula` of length 2.

## Arguments

- ReturnNumber:

  Numeric vector of return positions, starting at 1.

- KeepReturns:

  Numeric return numbers to report, sorted in increasing order. The
  default is `c(1, 2, 3, 4)`. Use `NULL` for observed categories.
  Requested labels must be in the range 1 to 10.

- z:

  Optional point heights in metres. The default, `NULL`, supplies no
  heights.

- zmin:

  Optional height cutoff in metres. The default, `NA`, uses all heights.
  A supplied cutoff retains only heights strictly greater than `zmin`.

## Value

A named list of counts, `n_return_<number>`. Requested categories that
are absent have `NA` counts.

## Details

If only returns 1 and 3 occur, `n_return_3` gives the third-return count
and `n_return_2` is `NA`. Missing return numbers are omitted. If no
return numbers can be reported, the function errors. Supplying a cutoff
without heights produces a warning and leaves counts unfiltered.

## References

ASPRS, LAS specification, point data record field *Return Number*.
<https://github.com/ASPRSorg/LAS>.

## See also

Use `.metrics_echo2` as a lidR formula with default arguments.

## Examples

``` r
metrics_echo2(c(1L, 3L, 3L))
#> $n_return_1
#> [1] 1
#> 
#> $n_return_2
#> [1] NA
#> 
#> $n_return_3
#> [1] 2
#> 
#> $n_return_4
#> [1] NA
#> 
metrics_echo2(c(1L, 3L, 3L), KeepReturns = NULL)
#> $n_return_1
#> [1] 1
#> 
#> $n_return_3
#> [1] 2
#> 
```
