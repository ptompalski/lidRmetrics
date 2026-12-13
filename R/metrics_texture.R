#' Canopy height texture
#'
#' Create a canopy height model (CHM) from the point cloud and summarize
#' adjacent canopy heights using a grey-level co-occurrence matrix (GLCM).
#'
#' @inheritParams metrics_rumple
#' @param chm_algorithm lidR canopy rasterization algorithm. The default,
#'   \code{NULL}, uses \code{lidR::p2r(na.fill = lidR::knnidw())}.
#' @param ... Additional arguments passed to \code{ForestTools::glcm()}.
#' @seealso Use \code{.metrics_texture} as a lidR formula with default arguments with 1-unit cells.
#' @return A named list of GLCM statistics. The documented default backend
#'   returns contrast, dissimilarity, homogeneity, angular second moment,
#'   entropy, mean, variance and correlation in grey-level units or as
#'   dimensionless statistics. An empty point selection or a failed GLCM
#'   calculation returns an empty list. Rasterization can report errors.
#' @details Canopy heights are rounded to three decimal places and remaining
#'   missing cells are set to zero before computing texture. With terra output
#'   and default GLCM settings, the native path supports ForestTools 1.0.3 and
#'   GLCMTextures 0.6.3. With lidR 4.3.3, fully occupied grids at supported
#'   power-of-two resolutions can also use native canopy maxima. Grids with
#'   gaps use lidR's default interpolation. Custom algorithms, GLCM options
#'   and unsupported configurations use lidR and ForestTools implementations.
#' @references Haralick, R. M., Shanmugam, K. and Dinstein, I. (1973).
#'   Textural features for image classification.
#'   \doi{10.1109/TSMC.1973.4309314}. See \code{\link[lidR]{rasterize_canopy}}
#'   and the ForestTools \code{glcm()} help for raster and GLCM options.
#' @export
#' @examples
#' if (requireNamespace("ForestTools", quietly = TRUE)) {
#'   xy <- expand.grid(x = 0:3, y = 0:3)
#'   metrics_texture(as.double(xy$x), as.double(xy$y), as.double(seq_len(nrow(xy))),
#'                   pixel_size = 1)
#' }

metrics_texture <- function(x, y, z, pixel_size, zmin=NA, chm_algorithm = NULL, ...) {
  if (!is.na(zmin)) assert_is_a_number(zmin)
  assert_all_are_positive(pixel_size)

  default_canopy <- is.null(chm_algorithm)
  native <- default_canopy && length(substitute(list(...))) == 1L &&
    identical(getOption("lidR.raster.default"), "terra")
  if (native && height_scalar(pixel_size) && (is.na(zmin) || height_scalar(zmin)) &&
      is.null(attributes(x)) && is.null(attributes(y)) && is.null(attributes(z)) &&
      identical(as.character(getNamespaceVersion("lidR")), "4.3.3")) {
    grid <- texture_canopy_cpp(x, y, z, pixel_size, if (is.na(zmin)) NA_real_ else zmin)
    if (!is.null(grid) && native_texture_backend()) {
      result <- texture_from_heights(round(grid$heights, 3L), grid$columns)
      if (!is.null(result)) return(result)
    }
  }

  if (default_canopy) {
    chm_algorithm <- lidR::p2r(na.fill = lidR::knnidw())
  }

  data <- data.table::data.table(X = x, Y = y, Z = z)
  if (!is.na(zmin)) {
    data <- dplyr::filter(data, Z > zmin)
  }
  if (!nrow(data)) return(list())

  las <- lidR::LAS(data, header = rlas::header_create(data), check = FALSE)
  chm <- lidR::rasterize_canopy(las, res = pixel_size, algorithm = chm_algorithm)
  if (native && inherits(chm, "SpatRaster") && nrow(chm) > 1L && native_texture_backend()) {
    heights <- terra::values(chm, mat = FALSE)
    heights[is.na(heights)] <- 0
    result <- texture_from_heights(heights, ncol(chm))
    if (!is.null(result)) return(result)
  }

  chm[is.na(chm)] <- 0
  texture <- NULL
  try({
    texture <- ForestTools::glcm(chm, ...)
  }, silent = TRUE)
  as.list(texture)
}

# Check ForestTools and GLCMTextures versions against the verified native defaults.
native_texture_backend <- function() {
  (isNamespaceLoaded("ForestTools") || requireNamespace("ForestTools", quietly = TRUE)) &&
    identical(as.character(getNamespaceVersion("ForestTools")), "1.0.3") &&
    isNamespaceLoaded("GLCMTextures") &&
    identical(as.character(getNamespaceVersion("GLCMTextures")), "0.6.3")
}

# Quantize row-major CHM heights into 32 levels as ForestTools does.
# Return NULL for unsupported breaks.
texture_from_heights <- function(heights, columns) {
  limits <- range(heights)
  if (!is.finite(limits[2L] - limits[1L])) return(NULL)
  if (limits[1L] == limits[2L]) {
    levels <- rep.int(1L, length(heights))
  } else {
    # ForestTools uses left-closed bins with the upper endpoint included.
    breaks <- seq(limits[1L], limits[2L], length.out = 33L)
    if (anyDuplicated(breaks)) return(NULL)
    levels <- .bincode(heights, breaks, right = FALSE, include.lowest = TRUE)
  }
  texture_glcm_cpp(levels, columns)
}

#' @rdname metrics_texture
#' @export
.metrics_texture = ~metrics_texture(X,Y,Z,1)


