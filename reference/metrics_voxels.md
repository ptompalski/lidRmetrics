# Voxel occupancy and vertical structure

Round a point cloud to a regular three-dimensional grid and summarize
occupancy, the height distribution of occupied cells and canopy volume
classes.

## Usage

``` r
metrics_voxels(x, y, z, vox_size = 1, zmin = NA)

.metrics_voxels
```

## Format

An object of class `formula` of length 2.

## Arguments

- x, y:

  Numeric horizontal coordinates in the input coordinate units, normally
  metres.

- z:

  Numeric point heights in metres, typically normalized heights above
  ground.

- vox_size:

  Voxel side length in the coordinate units. The default is 1.

- zmin:

  Optional cutoff in metres, applied strictly to rounded voxel heights.
  The default, `NA`, keeps all voxels.

## Value

A named list with the occupied voxel count (`vn`), percentage of
occupied voxels in the bounding grid (`vFRall`) and percentage within
occupied columns up to each column's top (`vFRcanopy`). Vertical
histogram metrics are `vzsd`, `vzcv` and `vzrumple`. Canopy classes are
percentages named `OpenGapSpace`, `ClosedGapSpace`, `Euphotic` and
`Oligophotic`. An empty selection returns `NULL`. Absent canopy classes
have `NA` percentages. Undefined histogram summaries can be non-finite.

## Details

Open and closed gaps are empty voxels above and below the highest
occupied voxel within a column. Occupied voxels at or above 0.65 times
their column's top elevation are euphotic and the rest are oligophotic.
The histogram bins occupied heights at the voxel spacing and scales the
counts to 0–1. `vzsd` is their sample standard deviation and `vzcv` is
their coefficient of variation in percent. `vzrumple` uses the Euclidean
distance between the scaled histogram frequencies and their lower bin
edges, divided by the histogram height.

## References

Lefsky, M. A., Cohen, W. B., Acker, S. A., Parker, G. G., Spies, T. A.
and Harding, D. (1999). Lidar remote sensing of the canopy structure and
biophysical properties of Douglas-fir western hemlock forests. Remote
Sensing of Environment, 70, 339–361.
[doi:10.1016/S0034-4257(99)00052-8](https://doi.org/10.1016/S0034-4257%2899%2900052-8)
.

## See also

Use `.metrics_voxels` as a lidR formula with default arguments with
1-unit voxels.

## Examples

``` r
metrics_voxels(c(0, 0, 0, 1), c(0, 0, 0, 1), c(0, 1, 3, 1))
#> $vn
#> [1] 4
#> 
#> $vFRall
#> [1] 25
#> 
#> $vFRcanopy
#> [1] 66.66667
#> 
#> $vzrumple
#> [1] 0.7286043
#> 
#> $vzsd
#> [1] 0.5091751
#> 
#> $vzcv
#> [1] 114.5644
#> 
#> $OpenGapSpace
#> [1] 25
#> 
#> $ClosedGapSpace
#> [1] 25
#> 
#> $Euphotic
#> [1] 25
#> 
#> $Oligophotic
#> [1] 25
#> 
```
