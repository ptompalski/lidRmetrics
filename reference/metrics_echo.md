# Counts, percentages and ratios by echo class

Classify valid points by position in their pulse and by the number of
returns in their pulse.

## Usage

``` r
metrics_echo(ReturnNumber, NumberOfReturns, z = NULL, zmin = NA)

.metrics_echo
```

## Format

An object of class `formula` of length 2.

## Arguments

- ReturnNumber:

  Numeric vector of return positions, starting at 1.

- NumberOfReturns:

  Numeric vector giving the total returns for each point's pulse.

- z:

  Optional point heights in metres. The default, `NULL`, supplies no
  heights.

- zmin:

  Optional height cutoff in metres. The default, `NA`, uses all heights.
  A supplied cutoff retains only heights strictly greater than `zmin`.

## Value

A named list with counts prefixed by `n_` and percentages prefixed by
`p_` for first, intermediate, last, single and multiple returns. The
intermediate percentage retains the name `p_intermidiate`. The three
ratios are `ratio_last_first`, `ratio_intermediate_first` and
`ratio_multiple_single`.

## Details

A first return has position 1. Last returns have position equal to their
pulse total and exclude single returns. Intermediate returns fall
between the first and last. Single and multiple return categories use
the pulse total. Percentages use the count of valid records after height
filtering. Records with non-positive numbers or a return position beyond
the pulse total are excluded. Empty input gives missing values. If all
records are invalid, percentages are `NaN`. A ratio with a zero
denominator is `NA`. A cutoff supplied without heights generates a
warning and leaves counts unfiltered.

## References

ASPRS, LAS specification, point data record fields *Return Number* and
*Number of Returns*. <https://github.com/ASPRSorg/LAS>.

## See also

Use `.metrics_echo` as a lidR formula with default arguments.

## Examples

``` r
metrics_echo(c(1L, 1L, 2L, 3L), c(1L, 3L, 3L, 3L))
#> $n_first
#> [1] 2
#> 
#> $n_intermediate
#> [1] 1
#> 
#> $n_last
#> [1] 1
#> 
#> $n_single
#> [1] 1
#> 
#> $n_multiple
#> [1] 3
#> 
#> $p_first
#> [1] 50
#> 
#> $p_intermidiate
#> [1] 25
#> 
#> $p_last
#> [1] 25
#> 
#> $p_single
#> [1] 25
#> 
#> $p_multiple
#> [1] 75
#> 
#> $ratio_last_first
#> [1] 0.5
#> 
#> $ratio_intermediate_first
#> [1] 0.5
#> 
#> $ratio_multiple_single
#> [1] 3
#> 
```
