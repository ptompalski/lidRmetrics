# Interval metrics

Compute the percentage of points falling within user-defined height
intervals.

## Usage

``` r
metrics_interval(
  z,
  zintervals = c(0, 0.15, 2, 5, 10, 20, 30),
  zmin = NA_real_,
  right = FALSE
)

.metrics_interval
```

## Format

An object of class `formula` of length 2.

## Arguments

- z:

  Numeric point heights in metres, typically normalized heights above
  ground.

- zintervals:

  Numeric, strictly increasing. Interior breakpoints for height
  intervals in metres. The default is `c(0, 0.15, 2, 5, 10, 20, 30)`.
  The full set of breaks used is `c(-Inf, zintervals, Inf)`, producing:

  - a "below" bin: `(-Inf, zintervals[1])`

  - interior bins: `[zintervals[i], zintervals[i+1])`

  - an "above" bin: `[zintervals[length(zintervals)], Inf)`

  With `right = FALSE`, bins include their left boundaries and exclude
  their right boundaries, subject to histogram boundary tolerance.

- zmin:

  Optional height cutoff in metres. The default, `NA`, uses all heights.
  A supplied cutoff retains only heights strictly greater than `zmin`.

- right:

  Logical, default `FALSE`. Controls whether intervals are right-closed
  (`TRUE`) or right-open (`FALSE`).

## Value

A named list of percentages for each interval. If there are no retained
points, the percentages are zero.

## Details

Counts follow the binning used by:


      breaks <- c(-Inf, zintervals, Inf)
      hist(z, breaks = breaks, plot = FALSE, right = FALSE, include.lowest = FALSE)

Using \`right = FALSE\` enforces left-closed, right-open bins
(\`\[a,b)\`), which guarantees, for example, that \`0\` is included in
\`\[0, next)\` rather than the "below" bin. Proportions are the counts
divided by the number of points remaining after optional \`zmin\`
filtering, multiplied by 100. Non-finite values do not contribute to the
bin counts.

Output names follow:

- `pz_below_<first>` for the below bin

- `pz_<a>-<b>` for each interior `[a,b)` bin

- `pz_above_<last>` for the above bin

## References

[`hist`](https://rdrr.io/r/graphics/hist.html) for bin closure and
boundary tolerance.

## See also

Use `.metrics_interval` as a lidR formula with default arguments.

## Examples

``` r
metrics_interval(c(-1, 0, 1, 2, 3), zintervals = c(0, 2))
#> $pz_below_0
#> [1] 20
#> 
#> $`pz_0-2`
#> [1] 40
#> 
#> $pz_above_2
#> [1] 40
#> 
metrics_interval(c(-1, 0, 1, 2, 3), zintervals = c(0, 2), right = TRUE)
#> $pz_below_0
#> [1] 40
#> 
#> $`pz_0-2`
#> [1] 40
#> 
#> $pz_above_2
#> [1] 20
#> 
```
