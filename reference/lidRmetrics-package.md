# lidRmetrics: Additional Metric Functions for the lidR Package

Computes forestry metrics from airborne laser scanning point clouds for
use with the 'lidR' package. Individual metrics and predefined sets
summarize point heights, returns, canopy structure, and texture.

## Details

The metric functions accept point attributes as vectors. Pass a formula
to lidR to apply the same metrics to clouds, plots or pixels.

## References

Use `citation("lidRmetrics")` for the package citation. Individual help
pages identify method and implementation sources.

## See also

Useful links:

- <https://ptompalski.github.io/lidRmetrics/>

## Author

**Maintainer**: Piotr Tompalski <piotr.tompalski@gmail.com>

Other contributors:

- Jean-Romain Roussel \[contributor\]

- Murray Woods \[contributor\]

- Leonard Hambrecht \[contributor\]

## Examples

``` r
metrics_basic(c(0, 1, 4, 5))
#> $n
#> [1] 4
#> 
#> $zmax
#> [1] 5
#> 
#> $zmin
#> [1] 0
#> 
#> $zmean
#> [1] 2.5
#> 
#> $zvar
#> [1] 5.666667
#> 
#> $zsd
#> [1] 2.380476
#> 
#> $zcv
#> [1] 95.21905
#> 
#> $zskew
#> [1] 0
#> 
#> $zkurt
#> [1] 1.221453
#> 
```
