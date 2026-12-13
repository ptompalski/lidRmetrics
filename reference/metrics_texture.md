# Canopy height texture

Create a canopy height model (CHM) from the point cloud and summarize
adjacent canopy heights using a grey-level co-occurrence matrix (GLCM).

## Usage

``` r
metrics_texture(x, y, z, pixel_size, zmin = NA, chm_algorithm = NULL, ...)

.metrics_texture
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

- chm_algorithm:

  lidR canopy rasterization algorithm. The default, `NULL`, uses
  `lidR::p2r(na.fill = lidR::knnidw())`.

- ...:

  Additional arguments passed to
  [`ForestTools::glcm()`](https://rdrr.io/pkg/ForestTools/man/glcm.html).

## Value

A named list of GLCM statistics. The documented default backend returns
contrast, dissimilarity, homogeneity, angular second moment, entropy,
mean, variance and correlation in grey-level units or as dimensionless
statistics. An empty point selection or a failed GLCM calculation
returns an empty list. Rasterization can report errors.

## Details

Canopy heights are rounded to three decimal places and remaining missing
cells are set to zero before computing texture. With terra output and
default GLCM settings, the native path supports ForestTools 1.0.3 and
GLCMTextures 0.6.3. With lidR 4.3.3 or 4.3.4, fully occupied grids at
supported power-of-two resolutions can also use native canopy maxima.
Eligible grids with gaps reuse lidR's interpolation on the canopy cell
centres. Custom algorithms, GLCM options and unsupported configurations
use lidR and ForestTools implementations.

## References

Haralick, R. M., Shanmugam, K. and Dinstein, I. (1973). Textural
features for image classification.
[doi:10.1109/TSMC.1973.4309314](https://doi.org/10.1109/TSMC.1973.4309314)
. See [`rasterize_canopy`](https://rdrr.io/pkg/lidR/man/rasterize.html)
and the ForestTools `glcm()` help for raster and GLCM options.

## See also

Use `.metrics_texture` as a lidR formula with default arguments with
1-unit cells.

## Examples

``` r
if (requireNamespace("ForestTools", quietly = TRUE)) {
  xy <- expand.grid(x = 0:3, y = 0:3)
  metrics_texture(as.double(xy$x), as.double(xy$y), as.double(seq_len(nrow(xy))),
                  pixel_size = 1)
}
#> $glcm_contrast
#> [1] 47.05
#> 
#> $glcm_dissimilarity
#> [1] 6.35
#> 
#> $glcm_homogeneity
#> [1] 0.06332138
#> 
#> $glcm_ASM
#> [1] 0.025
#> 
#> $glcm_entropy
#> [1] 3.688879
#> 
#> $glcm_mean
#> [1] 17.625
#> 
#> $glcm_variance
#> [1] 67.28438
#> 
#> $glcm_correlation
#> [1] 0.6503646
#> 
```
