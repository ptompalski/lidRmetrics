#' Three-dimensional box-counting dimension
#'
#' Estimate how the number of occupied cubes changes with their size in a
#' point cloud. The estimate describes structure over the supplied scales.
#'
#' @inheritParams metrics_rumple
#' @param box_sizes At least three distinct, finite, positive cube edge lengths
#'   in metres. The default is 2, 4, 8 and 16 m for area-based ALS.
#' @param zmin Optional height cutoff in metres. Only points with \code{z > zmin}
#'   are retained. The default, \code{NA}, keeps all points.
#' @param origin Numeric XYZ coordinates of the shared grid origin, in metres.
#'   The default is \code{c(0, 0, 0)}.
#' @param counts Logical. Set to \code{TRUE} to include the occupied cube count
#'   at each box size.
#' @return A named list with the dimensionless slope (\code{Db}), R-squared
#'   (\code{Db_r2}), root mean squared log-count residual (\code{Db_rmse},
#'   using the number of fitted scales as the denominator), number of fitted
#'   scales (\code{Db_nscales}), and intercept (\code{Db_intercept}). An empty
#'   selection has zero fitted scales and \code{NA} fit statistics. Constant
#'   counts give a zero slope, zero RMSE and \code{NA} R-squared.
#'   With \code{counts = TRUE}, one numeric count per size is appended in order
#'   of increasing size. Names encode the edge length in metres, such as
#'   \code{Nbox_2m} or \code{Nbox_2.5m}. An empty selection has zero occupied
#'   cubes at every size.
#' @details Supply finite XYZ vectors in metres and use heights above ground
#'   when comparing canopy structure. Cubes include their lower faces and
#'   exclude their upper faces. The same origin is used at every scale.
#'   The fit regresses the natural log of occupied cube counts on the natural
#'   log of inverse edge length, using every supplied scale.
#'   Small boxes can approach one occupied box per sampled point, especially
#'   in sparse clouds. Large boxes can span much of a small plot. Select
#'   scales appropriate to point density and footprint, and use the same
#'   scales, origin and filtering when comparing cells or surveys.
#' @seealso Use \code{.metrics_boxdim} as a lidR formula with default arguments.
#' @references Seidel, D. (2018). A holistic approach to determine tree structural
#'   complexity based on laser scanning data and fractal analysis.
#'   Ecology and Evolution, 8, 128--134. \doi{10.1002/ece3.3661}.
#'
#'   Seidel, D. et al. (2020). Deriving stand structural complexity from airborne
#'   laser scanning data: What does it tell us about a forest?
#'   Remote Sensing, 12, 1854. \doi{10.3390/rs12111854}.
#' @export
#' @examples
#' metrics_boxdim(0:15, rep(0, 16), rep(3, 16))
#' metrics_boxdim(0:15, rep(0, 16), rep(3, 16), box_sizes = c(1, 2, 4, 8), counts = TRUE)
metrics_boxdim <- function(x, y, z, box_sizes = c(2, 4, 8, 16), zmin = NA,
                           origin = c(0, 0, 0), counts = FALSE) {
  if (!all(vapply(list(x, y, z), is.vector, logical(1), mode = "numeric")) ||
      !all(is.finite(x)) || !all(is.finite(y)) || !all(is.finite(z))) {
    stop("x, y and z must be finite numeric vectors.", call. = FALSE)
  }
  if (length(x) != length(y) || length(x) != length(z)) {
    stop("x, y and z must have the same length.", call. = FALSE)
  }
  if (!is.vector(box_sizes, "numeric") || length(box_sizes) < 3L ||
      any(!is.finite(box_sizes) | box_sizes <= 0) || anyDuplicated(box_sizes)) {
    stop("box_sizes must contain at least three distinct, finite, positive lengths.",
         call. = FALSE)
  }
  if (!is.vector(origin, "numeric") || length(origin) != 3L || any(!is.finite(origin))) {
    stop("origin must contain three finite numeric XYZ coordinates.", call. = FALSE)
  }
  if (length(zmin) != 1L ||
      !(is.vector(zmin, "numeric") || identical(zmin, NA)) ||
      is.nan(zmin) || is.infinite(zmin)) {
    stop("zmin must be a finite number or NA.", call. = FALSE)
  }
  if (!is.vector(counts, "logical") || length(counts) != 1L || is.na(counts)) {
    stop("counts must be TRUE or FALSE.", call. = FALSE)
  }

  box_sizes <- sort(box_sizes)
  log_inverse <- -log(box_sizes)
  if (anyDuplicated(log_inverse)) {
    stop("box_sizes must be distinct on the log scale.", call. = FALSE)
  }
  if (!is.na(zmin)) {
    keep <- z > zmin
    x <- x[keep]
    y <- y[keep]
    z <- z[keep]
  }
  if (length(z)) {
    occupied <- box_counts_cpp(x, y, z, box_sizes, origin)
    log_count <- log(occupied)
    mean_x <- mean(log_inverse)
    mean_y <- mean(log_count)
    centered_x <- log_inverse - mean_x
    centered_y <- log_count - mean_y
    slope <- sum(centered_x * centered_y) / sum(centered_x^2)
    squared_error <- sum((centered_y - slope * centered_x)^2)
    total_variation <- sum(centered_y^2)
    r2 <- if (total_variation > 0) 1 - squared_error / total_variation else NA_real_
    result <- list(Db = slope, Db_r2 = r2, Db_rmse = sqrt(squared_error / length(box_sizes)),
                   Db_nscales = length(box_sizes), Db_intercept = mean_y - slope * mean_x)
  } else {
    occupied <- numeric(length(box_sizes))
    result <- list(Db = NA_real_, Db_r2 = NA_real_, Db_rmse = NA_real_, Db_nscales = 0L,
                   Db_intercept = NA_real_)
  }

  if (counts) {
    # Keep common sizes readable while preserving distinct floating-point sizes.
    labels <- sprintf("%.15g", box_sizes)
    needs_precision <- as.numeric(labels) != box_sizes
    labels[needs_precision] <- sprintf("%.17g", box_sizes[needs_precision])
    names(occupied) <- paste0("Nbox_", labels, "m")
    result <- c(result, as.list(occupied))
  }
  result
}

#' @rdname metrics_boxdim
#' @export
.metrics_boxdim <- ~metrics_boxdim(X, Y, Z)
