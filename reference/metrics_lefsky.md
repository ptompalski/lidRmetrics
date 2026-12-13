# Canopy volume classes

Canopy volume classes based on Lefsky et al 1999 (see references),
modified. A voxel representation of a forest stand is divided into four
classes including: open gap space, closed gap space, euphotic zone, and
oligophotic zone. This function is meant to be used within
metrics_voxels.

## Usage

``` r
metrics_lefsky(x, y, z, n)
```

## Arguments

- x, y, z:

  Numeric voxel coordinates in the same units as the grid, typically
  metres.

- n:

  Point count in each voxel. Use `NA` for an empty voxel.

## Value

A named list of class percentages. Columns without occupied voxels are
excluded. Absent classes and grids of at most two voxels give missing
percentages. Occupied voxels at or above 0.65 times their column maximum
are euphotic.

## References

Lefsky, M. A., Cohen, W. B., Acker, S. A., Parker, G. G., Spies, T. A.,
& Harding, D. (1999). Lidar Remote Sensing of the Canopy Structure and
Biophysical Properties of Douglas-Fir Western Hemlock Forests. Remote
Sensing of Environment, 70(3), 339-361.
doi:10.1016/S0034-4257(99)00052-8

## Examples

``` r
lidRmetrics:::metrics_lefsky(c(0, 0, 0, 1), c(0, 0, 0, 0), c(1, 2, 3, 1),
                            c(2L, NA_integer_, 1L, 1L))
#> $OpenGapSpace
#> [1] NA
#> 
#> $ClosedGapSpace
#> [1] 25
#> 
#> $Euphotic
#> [1] 50
#> 
#> $Oligophotic
#> [1] 25
#> 
```
