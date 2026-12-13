# Predefined point cloud metric sets

Compute commonly used combinations of point cloud metrics.

## Usage

``` r
metrics_set1(
  z,
  zmin = NA,
  threshold = c(2, 5),
  dz = 1,
  interval_count = 10,
  zintervals = c(0, 0.15, 2, 5, 10, 20, 30)
)

.metrics_set1

metrics_set2(
  z,
  ReturnNumber,
  NumberOfReturns,
  zmin = NA,
  threshold = c(2, 5),
  dz = 1,
  interval_count = 10,
  zintervals = c(0, 0.15, 2, 5, 10, 20, 30),
  KeepReturns = c(1, 2, 3, 4)
)

.metrics_set2

metrics_set3(
  x,
  y,
  z,
  i,
  ReturnNumber,
  NumberOfReturns,
  zmin = NA,
  threshold = c(2, 5),
  dz = 1,
  interval_count = 10,
  zintervals = c(0, 0.15, 2, 5, 10, 20, 30),
  pixel_size = 1,
  vox_size = 1,
  KeepReturns = c(1, 2, 3, 4)
)

.metrics_set3
```

## Format

An object of class `formula` of length 2.

An object of class `formula` of length 2.

An object of class `formula` of length 2.

## Arguments

- z:

  Numeric point heights in metres, typically normalized heights above
  ground.

- zmin:

  Optional height cutoff in metres. The default, `NA`, uses all heights.
  Components that use the cutoff keep heights strictly above it.

- threshold:

  Numeric vector of positive thresholds in metres. The default
  thresholds are 2 and 5 metres.

- dz:

  Layer thickness in metres used for entropy. The default is 1.

- interval_count:

  Number of intervals. The default is 10.

- zintervals:

  Numeric, strictly increasing. Interior breakpoints for height
  intervals in metres. The default is `c(0, 0.15, 2, 5, 10, 20, 30)`.
  The full set of breaks used is `c(-Inf, zintervals, Inf)`, producing:

  - a "below" bin: `(-Inf, zintervals[1])`

  - interior bins: `[zintervals[i], zintervals[i+1])`

  - an "above" bin: `[zintervals[length(zintervals)], Inf)`

  With `right = FALSE`, bins include their left boundaries and exclude
  their right boundaries, subject to histogram boundary tolerance.

- ReturnNumber:

  Numeric vector of return positions, starting at 1.

- NumberOfReturns:

  Numeric vector giving the total returns for each point's pulse.

- KeepReturns:

  Numeric return numbers to report, sorted in increasing order. The
  default is `c(1, 2, 3, 4)`. Use `NULL` for observed categories.
  Requested labels must be in the range 1 to 10.

- x, y:

  Numeric horizontal coordinates in the input units, normally metres.

- i:

  Numeric intensity for each height, in the input sensor's intensity
  units.

- pixel_size:

  Horizontal cell width for rumple. The default is 1 in the input
  coordinate units.

- vox_size:

  Voxel side length in the coordinate units. The default is 1.

## Value

A named list that combines the individual metric results with their
original units, order and edge-case values. When there are no occupied
voxels, set 3 omits the voxel components.

## Details

The sets concatenate component outputs in the following order.

- `metrics_set1()`:

  Included metrics:
  [`metrics_basic()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_basic.md),
  [`metrics_percentiles()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_percentiles.md),
  [`metrics_percabove()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_percabove.md),
  [`metrics_dispersion()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_dispersion.md),
  [`metrics_canopydensity()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_canopydensity.md),
  [`metrics_Lmoments()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_Lmoments.md),
  [`metrics_lad()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_lad.md),
  [`metrics_interval()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_interval.md).

- `metrics_set2()`:

  Included metrics: All metrics in `metrics_set1()`,
  [`metrics_echo()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_echo.md),
  and
  [`metrics_echo2()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_echo2.md).

- `metrics_set3()`:

  Included metrics: All metrics in `metrics_set2()`,
  [`metrics_kde()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_kde.md),
  [`metrics_HOME()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_HOME.md),
  [`metrics_rumple()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_rumple.md),
  [`metrics_voxels()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_voxels.md)

Texture metrics are available separately through
[`metrics_texture()`](https://ptompalski.github.io/lidRmetrics/reference/metrics_texture.md).
In set 3, rumple uses all input points. Voxels apply `zmin` after
rounding heights, and the other components apply it to original heights.
The LAD component uses its own default layer thickness in every set.

## References

See the references and details in
[`metrics_basic`](https://ptompalski.github.io/lidRmetrics/reference/metrics_basic.md),
[`metrics_echo`](https://ptompalski.github.io/lidRmetrics/reference/metrics_echo.md)
and the help pages for the other components.

## See also

The formulas `.metrics_set1`, `.metrics_set2` and `.metrics_set3` call
their respective sets with default arguments.

## Examples

``` r
if (requireNamespace("Lmoments", quietly = TRUE)) {
  z <- c(0, 1, 3, 4, 5, 8)
  rn <- c(1L, 1L, 2L, 1L, 2L, 1L)
  nr <- c(1L, 2L, 2L, 2L, 2L, 1L)
  metrics_set1(z, zmin = 0)
  metrics_set2(z, rn, nr, KeepReturns = c(1, 2))
  if (requireNamespace("geometry", quietly = TRUE)) {
    metrics_set3(c(0, 0, 2, 2, 0, 2), c(0, 0, 0, 0, 2, 2), z,
                 c(1, 4, 2, 8, 2, 1), rn, nr)
  }
}
#> Error in geometry::delaunayn(X[, 1:2], options = "QbB"): Received error code 1 from qhull. Qhull error:
#> QH6239 Qhull precision error: initial Delaunay input sites are cocircular or cospherical.  Use option 'Qz' for the Delaunay triangulation or Voronoi diagram of cocircular/cospherical points; it adds a point "at infinity".  Alternatively use option 'QJ' to joggle the input.  Use option 'Qs' to search all points for the initial simplex.
#> 
#> input sites with last coordinate projected to a paraboloid
#> - p3(v4):   0.5   0.5   0.5
#> - p2(v3):  -0.5   0.5  0.25
#> - p1(v2):   0.5  -0.5  0.25
#> - p0(v1):  -0.5  -0.5     0
#> 
#> While executing:  | qhull d Qbb T0 QbB  Qt
#> Options selected for Qhull 2020.2.r 2020/08/31:
#>   run-id 1282721718  delaunay  Qbbound-last  QbBound-unit-box 0.5  Qtriangulate
#>   _pre-merge  _zero-centrum  Pgood  _max-width  1  Error-roundoff 6.9e-16
#>   _one-merge 4.9e-15  _near-inside 2.4e-14  Visible-distance 1.4e-15
#>   U-max-coplanar 1.4e-15  Width-outside 2.8e-15  _wide-facet 8.3e-15
#>   _maxoutside 5.5e-15
#> 
#> 
#> 'rumple_index' returned NA.
#> $n
#> [1] 6
#> 
#> $zmax
#> [1] 8
#> 
#> $zmin
#> [1] 0
#> 
#> $zmean
#> [1] 3.5
#> 
#> $zvar
#> [1] 8.3
#> 
#> $zsd
#> [1] 2.880972
#> 
#> $zcv
#> [1] 82.31349
#> 
#> $zskew
#> [1] 0.329842
#> 
#> $zkurt
#> [1] 2.105531
#> 
#> $zq1
#> [1] 0.05
#> 
#> $zq5
#> [1] 0.25
#> 
#> $zq10
#> [1] 0.5
#> 
#> $zq15
#> [1] 0.75
#> 
#> $zq20
#> [1] 1
#> 
#> $zq25
#> [1] 1.5
#> 
#> $zq30
#> [1] 2
#> 
#> $zq35
#> [1] 2.5
#> 
#> $zq40
#> [1] 3
#> 
#> $zq45
#> [1] 3.25
#> 
#> $zq50
#> [1] 3.5
#> 
#> $zq55
#> [1] 3.75
#> 
#> $zq60
#> [1] 4
#> 
#> $zq65
#> [1] 4.25
#> 
#> $zq70
#> [1] 4.5
#> 
#> $zq75
#> [1] 4.75
#> 
#> $zq80
#> [1] 5
#> 
#> $zq85
#> [1] 5.75
#> 
#> $zq90
#> [1] 6.5
#> 
#> $zq95
#> [1] 7.25
#> 
#> $zq99
#> [1] 7.85
#> 
#> $pzabovemean
#> [1] 50
#> 
#> $pzabove2
#> [1] 66.66667
#> 
#> $pzabove5
#> [1] 16.66667
#> 
#> $ziqr
#> [1] 3.25
#> 
#> $zMADmean
#> [1] 2.166667
#> 
#> $zMADmedian
#> [1] 2
#> 
#> $CRR
#> [1] 0.4375
#> 
#> $zentropy
#> [1] 0.6666667
#> 
#> $zpcum1
#> [1] 0
#> 
#> $zpcum2
#> [1] 25
#> 
#> $zpcum3
#> [1] 25
#> 
#> $zpcum4
#> [1] 50
#> 
#> $zpcum5
#> [1] 50
#> 
#> $zpcum6
#> [1] 75
#> 
#> $zpcum7
#> [1] 100
#> 
#> $zpcum8
#> [1] 100
#> 
#> $zpcum9
#> [1] 100
#> 
#> $L1
#> [1] 3.5
#> 
#> $L2
#> [1] 1.766667
#> 
#> $L3
#> [1] 0.2
#> 
#> $L4
#> [1] 0.2666667
#> 
#> $Lskew
#> [1] 0.1132075
#> 
#> $Lkurt
#> [1] 0.1509434
#> 
#> $Lcoefvar
#> [1] 0.5047619
#> 
#> $lad_min
#> [1] 0
#> 
#> $lad_max
#> [1] 0.8109302
#> 
#> $lad_mean
#> [1] 0.3662041
#> 
#> $lad_cv
#> [1] 0.8773689
#> 
#> $lad_sum
#> [1] 2.197225
#> 
#> $pz_below_0
#> [1] 0
#> 
#> $`pz_0-0.15`
#> [1] 16.66667
#> 
#> $`pz_0.15-2`
#> [1] 16.66667
#> 
#> $`pz_2-5`
#> [1] 33.33333
#> 
#> $`pz_5-10`
#> [1] 33.33333
#> 
#> $`pz_10-20`
#> [1] 0
#> 
#> $`pz_20-30`
#> [1] 0
#> 
#> $pz_above_30
#> [1] 0
#> 
#> $n_first
#> [1] 4
#> 
#> $n_intermediate
#> [1] 0
#> 
#> $n_last
#> [1] 2
#> 
#> $n_single
#> [1] 2
#> 
#> $n_multiple
#> [1] 4
#> 
#> $p_first
#> [1] 66.66667
#> 
#> $p_intermidiate
#> [1] 0
#> 
#> $p_last
#> [1] 33.33333
#> 
#> $p_single
#> [1] 33.33333
#> 
#> $p_multiple
#> [1] 66.66667
#> 
#> $ratio_last_first
#> [1] 0.5
#> 
#> $ratio_intermediate_first
#> [1] 0
#> 
#> $ratio_multiple_single
#> [1] 2
#> 
#> $n_return_1
#> [1] 4
#> 
#> $n_return_2
#> [1] 2
#> 
#> $n_return_3
#> [1] NA
#> 
#> $n_return_4
#> [1] NA
#> 
#> $rumple
#> [1] NA
#> 
#> $vn
#> [1] 6
#> 
#> $vFRall
#> [1] 7.407407
#> 
#> $vFRcanopy
#> [1] 27.27273
#> 
#> $vzrumple
#> [1] 1.403122
#> 
#> $vzsd
#> [1] 0.3535534
#> 
#> $vzcv
#> [1] 94.2809
#> 
#> $OpenGapSpace
#> [1] 38.88889
#> 
#> $ClosedGapSpace
#> [1] 44.44444
#> 
#> $Euphotic
#> [1] 13.88889
#> 
#> $Oligophotic
#> [1] 2.777778
#> 
#> $kde_peaks_count
#> [1] 1
#> 
#> $kde_peak1_elev
#> [1] 3.119374
#> 
#> $kde_peak2_elev
#> [1] NA
#> 
#> $kde_peak3_elev
#> [1] NA
#> 
#> $kde_peak4_elev
#> [1] NA
#> 
#> $kde_peak1_value
#> [1] 0.1152266
#> 
#> $kde_peak2_value
#> [1] NA
#> 
#> $kde_peak3_value
#> [1] NA
#> 
#> $kde_peak4_value
#> [1] NA
#> 
#> $kde_peak1_diff
#> [1] NA
#> 
#> $kde_peak2_diff
#> [1] NA
#> 
#> $kde_peak3_diff
#> [1] NA
#> 
#> $HOME
#> [1] 4
#> 
```
