#' Canopy surface rumple index
#'
#' Select the highest original point in each horizontal grid cell and
#' triangulate the selected points to estimate surface roughness.
#'
#' @param x,y Numeric horizontal coordinates in the input coordinate units,
#'   normally metres.
#' @inheritParams metrics_basic
#' @param pixel_size Horizontal grid cell width in the same units as \code{x} and \code{y}.
#' @seealso Use \code{.metrics_rumple} as a lidR formula with default arguments with 1-unit cells.
#' @return A list with the dimensionless \code{rumple} index, the ratio of
#'   triangulated three-dimensional surface area to projected area.
#'   Selections with at most two usable surface points yield \code{NA}.
#'   Further triangulation limits are inherited from \code{lidR}.
#' @references \code{\link[lidR]{highest}} for point selection and
#'   \code{\link[lidR]{rumple_index}} for the triangulated surface ratio.
#' @export
#' @examples
#' if (requireNamespace("geometry", quietly = TRUE)) {
#'   metrics_rumple(c(0, 2, 0, 2), c(0, 0, 2, 2), c(1, 2, 3, 2), pixel_size = 1)
#' }

metrics_rumple <- function(x, y, z, pixel_size, zmin=NA) {
  if (!is.na(zmin)) assert_is_a_number(zmin)
  assert_all_are_positive(pixel_size)

  if (!is.na(zmin)) {
    filt <- z > zmin
    x <- x[filt]
    y <- y[filt]
    z <- z[filt]
  }
  if (length(z) <= 2L) return(list(rumple = NA_real_))

  # Older lidR versions retain their own highest() and raster layout behavior.
  if (height_scalar(pixel_size) &&
      is.null(attributes(x)) && is.null(attributes(y)) && is.null(attributes(z))) {
    version <- getNamespaceVersion("lidR")
    native_score <- identical(as.character(version), "4.3.3")
    if (native_score || utils::compareVersion(version, "4.3.3") >= 0L) {
      selected <- rumple_indices_cpp(x, y, z, pixel_size)
      if (!is.null(selected)) {
        return(list(rumple = rumple_score(x[selected], y[selected], z[selected], native_score)))
      }
    }
  }

  data <- data.table::data.table(X = x, Y = y, Z = z)
  las <- lidR::LAS(data, header = rlas::header_create(data), check = FALSE)
  top <- lidR::decimate_points(las, lidR::highest(pixel_size))
  list(rumple = lidR::rumple_index(x = top$X, y = top$Y, z = top$Z))
}

# Use lidR's tested Qhull settings and preserve its error reporting.
rumple_score <- function(x, y, z, native) {
  if (!native || !requireNamespace("geometry", quietly = TRUE)) {
    return(lidR::rumple_index(x, y, z))
  }
  if (length(x) <= 3L) return(NA_real_)

  X <- cbind(x, y, z)
  tryCatch({
    triangles <- suppressMessages(geometry::delaunayn(X[, 1:2], options = "QbB"))
    rumple_area_cpp(triangles, X)
  }, error = function(e) {
    message(paste0(e, "\n'rumple_index' returned NA."))
    if (getOption("lidR.debug")) dput(X[, 1:2])
    NA_real_
  })
}

#' @rdname metrics_rumple
#' @export
.metrics_rumple = ~metrics_rumple(X,Y,Z,1)
