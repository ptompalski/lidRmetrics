# Canopy surface rumple index

Select the highest original point in each horizontal grid cell and
triangulate the selected points to estimate surface roughness.

## Usage

``` r
metrics_rumple(x, y, z, pixel_size, zmin = NA)

.metrics_rumple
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

- pixel_size:

  Horizontal grid cell width in the same units as `x` and `y`.

- zmin:

  Optional height cutoff in metres. The default, `NA`, uses all heights.
  A supplied cutoff retains only heights strictly greater than `zmin`.

## Value

A list with the dimensionless `rumple` index, the ratio of triangulated
three-dimensional surface area to projected area. Selections with at
most two usable surface points yield `NA`. Further triangulation limits
are inherited from `lidR`.

## References

[`highest`](https://rdrr.io/pkg/lidR/man/sample_maxima.html) for point
selection and
[`rumple_index`](https://rdrr.io/pkg/lidR/man/nstdmetrics.html) for the
triangulated surface ratio.

## See also

Use `.metrics_rumple` as a lidR formula with default arguments with
1-unit cells.

## Examples

``` r
if (requireNamespace("geometry", quietly = TRUE)) {
  metrics_rumple(c(0, 2, 0, 2), c(0, 0, 2, 2), c(1, 2, 3, 2), pixel_size = 1)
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
#>   run-id 1214787824  delaunay  Qbbound-last  QbBound-unit-box 0.5  Qtriangulate
#>   _pre-merge  _zero-centrum  Pgood  _max-width  1  Error-roundoff 6.9e-16
#>   _one-merge 4.9e-15  _near-inside 2.4e-14  Visible-distance 1.4e-15
#>   U-max-coplanar 1.4e-15  Width-outside 2.8e-15  _wide-facet 8.3e-15
#>   _maxoutside 5.5e-15
#> 
#> 
#> 'rumple_index' returned NA.
#> $rumple
#> [1] NA
#> 
```
