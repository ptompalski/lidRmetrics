#' Canopy texture metrics
#' 
#' Generates a suite of GLCM (Grey-Level Co-Occurence Matrix) metrics of a canopy height model (CHM). CHM is calculated on the fly
#' to allow easy integration with e.g. \code{lidR::pixel_metrics} function.
#' 
#' @inheritParams metrics_rumple
#' @param chm_algorithm Function used to generate the CHM. By default \code{lidR::p2r(na.fill = lidR::knnidw())} is used.
#' @param ... additional parameters passed to \code{ForestTools::glcm()}.
#' @return A list. GLCM metrics.
#'
#' @details The canopy heights are rounded to three decimal places and
#' remaining missing cells are set to zero before calculating GLCM metrics.
#' With terra output and default GLCM settings, the native path supports
#' ForestTools 1.0.3 with GLCMTextures 0.6.3. With lidR 4.3.3,
#' fully occupied grids at supported power-of-two resolutions can also use
#' native canopy maxima. Grids with gaps use lidR's default interpolation.
#' Custom canopy algorithms, GLCM arguments and unsupported configurations
#' use \code{lidR::rasterize_canopy()} and \code{ForestTools::glcm()}.
#' 
#' 
#' @examples
#' library(lidR)
#' library(lidRmetrics)
#' LASfile <- system.file("extdata", "Megaplot.laz", package="lidR")
#' las <- readLAS(LASfile, select = "*", filter = "-keep_random_fraction 0.5")
#' 
#' m1 <- cloud_metrics(las, ~metrics_texture(x = X, y = Y, z = Z, pixel_size = 1))
#' 
#' m2 <- pixel_metrics(las, ~metrics_texture(x = X, y = Y, z = Z, pixel_size = 1), res = 20)
#' @export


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

native_texture_backend <- function() {
  (isNamespaceLoaded("ForestTools") || requireNamespace("ForestTools", quietly = TRUE)) &&
    identical(as.character(getNamespaceVersion("ForestTools")), "1.0.3") &&
    isNamespaceLoaded("GLCMTextures") &&
    identical(as.character(getNamespaceVersion("GLCMTextures")), "0.6.3")
}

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


