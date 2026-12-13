#' Predefined point cloud metric sets
#'
#' Compute commonly used combinations of point cloud metrics.
#'
#' @details The sets concatenate component outputs in the following order.
#' \describe{
#'   \item{\code{metrics_set1()}}{Included metrics: \code{metrics_basic()}, \code{metrics_percentiles()},  
#'   \code{metrics_percabove()}, \code{metrics_dispersion()},  \code{metrics_canopydensity()}, 
#'   \code{metrics_Lmoments()}, \code{metrics_lad()}, \code{metrics_interval()}.}
#'   \item{\code{metrics_set2()}}{Included metrics: All metrics in \code{metrics_set1()}, \code{metrics_echo()}, and \code{metrics_echo2()}.}
#'   \item{\code{metrics_set3()}}{Included metrics: All metrics in \code{metrics_set2()}, \code{metrics_kde()}, 
#'    \code{metrics_HOME()}, \code{metrics_rumple()},  \code{metrics_voxels()}}
#' }
#' Texture metrics are available separately through \code{metrics_texture()}.
#' In set 3, rumple uses all input points. Voxels apply \code{zmin} after
#' rounding heights, and the other components apply it to original heights.
#' The LAD component uses its own default layer thickness in every set.
#'
#' @inheritParams metrics_echo
#' @inheritParams metrics_HOME
#' @inheritParams metrics_echo2
#' @inheritParams metrics_percabove
#' @inheritParams metrics_canopydensity
#' @inheritParams metrics_interval
#' @inheritParams metrics_voxels
#' @param x,y Numeric horizontal coordinates in the input units, normally metres.
#' @param z Numeric point heights in metres, typically normalized heights above ground.
#' @param zmin Optional height cutoff in metres. The default, \code{NA}, uses
#'   all heights. Components that use the cutoff keep heights strictly above it.
#' @param dz Layer thickness in metres used for entropy. The default is 1.
#' @param pixel_size Horizontal cell width for rumple. The default is 1
#'   in the input coordinate units.
#' @return A named list that combines the individual metric results with
#'   their original units, order and edge-case values. When there are no
#'   occupied voxels, set 3 omits the voxel components.
#' @references See the references and details in \code{\link{metrics_basic}},
#'   \code{\link{metrics_echo}} and the help pages for the other components.
#' @seealso The formulas \code{.metrics_set1}, \code{.metrics_set2} and
#'   \code{.metrics_set3} call their respective sets with default arguments.
#' @examples
#' if (requireNamespace("Lmoments", quietly = TRUE)) {
#'   z <- c(0, 1, 3, 4, 5, 8)
#'   rn <- c(1L, 1L, 2L, 1L, 2L, 1L)
#'   nr <- c(1L, 2L, 2L, 2L, 2L, 1L)
#'   metrics_set1(z, zmin = 0)
#'   metrics_set2(z, rn, nr, KeepReturns = c(1, 2))
#'   if (requireNamespace("geometry", quietly = TRUE)) {
#'     metrics_set3(c(0, 0, 2, 2, 0, 2), c(0, 0, 0, 0, 2, 2), z,
#'                  c(1, 4, 2, 8, 2, 1), rn, nr)
#'   }
#' }


#' @rdname metrics_sets
#' @export
metrics_set1 <- function(z, 
                         zmin=NA, 
                         threshold = c(2,5), 
                         dz=1, 
                         interval_count=10, 
                         zintervals=c(0, 0.15, 2, 5, 10, 20, 30)) {
  
  out <- native_metric_set(z, zmin, threshold, dz, interval_count, zintervals)
  if (!is.null(out)) return(out)
  c(metrics_basic(z, zmin),
    metrics_percentiles(z, zmin),
    metrics_percabove(z, threshold, zmin),
    metrics_dispersion(z, dz, zmin),
    metrics_canopydensity(z, interval_count, zmin),
    metrics_Lmoments(z, zmin),
    metrics_lad(z, zmin),
    metrics_interval(z, zintervals, zmin))
}

#' @rdname metrics_sets
#' @export
.metrics_set1 = ~metrics_set1(Z)



#' @rdname metrics_sets
#' @export
metrics_set2  <- function(z, 
                          ReturnNumber,
                          NumberOfReturns,
                          zmin=NA, 
                          threshold = c(2,5), 
                          dz=1, 
                          interval_count=10, 
                          zintervals=c(0, 0.15, 2, 5, 10, 20, 30),
                          KeepReturns = c(1, 2, 3, 4)
                          ) {
  
  if (!missing(ReturnNumber) && !missing(NumberOfReturns)) {
    out <- native_metric_set(z, zmin, threshold, dz, interval_count, zintervals,
                             TRUE, ReturnNumber, NumberOfReturns, KeepReturns)
    if (!is.null(out)) return(out)
  }
  metric_set2_components(z, ReturnNumber, NumberOfReturns, zmin, threshold, dz,
                         interval_count, zintervals, KeepReturns)
}

# Compose set 2 in public output order when the native set path declines the input.
metric_set2_components <- function(z, returns, totals, zmin, threshold, dz,
                                   interval_count, zintervals, keep) {
  c(metrics_set1(z, zmin, threshold, dz, interval_count, zintervals),
    metrics_echo(returns, totals, z, zmin),
    metrics_echo2(returns, keep, z, zmin))
}

# Validate set options and dispatch the shared height and echo kernels when supported.
native_metric_set <- function(z, zmin, threshold, dz, interval_count, zintervals,
                              include_returns = FALSE, returns = NULL, totals = NULL,
                              keep = NULL, prepare_set3 = FALSE) {
  if (!native_heights(z, zmin) || !is.null(names(z)) || length(z) > .Machine$integer.max ||
      !native_height_thresholds(threshold) || !height_scalar(dz) || dz <= 0 ||
      !native_height_intervals(interval_count) || !is.vector(zintervals, "numeric") ||
      !length(zintervals) || length(zintervals) >= .Machine$integer.max - 1L ||
      !all(is.finite(zintervals) & zintervals >= 0) ||
      is.unsorted(zintervals, strictly = TRUE)) return(NULL)

  if (include_returns) {
    if (!is.vector(returns, "numeric") || !is.vector(totals, "numeric") ||
        length(returns) != length(z) || length(totals) != length(z)) return(NULL)
    if (!is.null(keep)) {
      if (!is.vector(keep, "numeric") || !length(keep) ||
          !all(is.finite(keep) & keep >= 1 & keep <= 10)) return(NULL)
      keep <- sort(keep)
      keep <- stats::setNames(as.double(keep), paste0("n_return_", keep))
    }
  }
  if (is.null(keep)) keep <- numeric()
  out <- metric_set_cpp(z, if (is.na(zmin)) NA_real_ else zmin, height_probabilities,
                        named_height_thresholds(threshold), interval_count, dz,
                        c(-Inf, zintervals, Inf), interval_metric_names(zintervals),
                        seq, lad_breaks, returns, totals, keep, prepare_set3)
  if (!is.null(out)) {
    require_lmoments()
    out <- fill_declined_lmoments(out, z, zmin, prepare_set3)
  }
  out
}

# Replace L-moment placeholders when the native kernel declines near-degenerate heights.
fill_declined_lmoments <- function(out, z, zmin, prepare_set3) {
  metrics <- if (prepare_set3) out$metrics else out
  start <- attr(metrics, "lmoments_fallback", exact = TRUE)
  if (is.null(start)) return(out)
  attr(metrics, "lmoments_fallback") <- NULL
  metrics[start + 0:6] <- metrics_Lmoments_legacy(z, zmin)
  if (prepare_set3) {
    out$metrics <- metrics
    out
  } else {
    metrics
  }
}

#' @rdname metrics_sets
#' @export
.metrics_set2 = ~metrics_set2(Z, ReturnNumber, NumberOfReturns)





#' @rdname metrics_sets
#' @export
metrics_set3  <- function(x, y, z, i,
                         ReturnNumber,NumberOfReturns,
                         zmin=NA, 
                         threshold = c(2,5), 
                         dz=1, 
                         interval_count=10, 
                         zintervals=c(0, 0.15, 2, 5, 10, 20, 30),
                         pixel_size=1,
                         vox_size=1,
                         KeepReturns = c(1, 2, 3, 4)) {

  prepared <- if (!missing(ReturnNumber) && !missing(NumberOfReturns)) {
    native_metric_set(z, zmin, threshold, dz, interval_count, zintervals,
                      TRUE, ReturnNumber, NumberOfReturns, KeepReturns, prepare_set3 = TRUE)
  }
  m_set2 <- if (is.null(prepared)) {
    metric_set2_components(z, ReturnNumber, NumberOfReturns, zmin, threshold, dz,
                           interval_count, zintervals, KeepReturns)
  } else {
    prepared$metrics
  }

  m_rumple <- metrics_rumple(x, y, z, pixel_size)
  m_vox <- metrics_voxels(x, y, z, vox_size, zmin)
  m_kde <- if (is.null(prepared)) metrics_kde(z, zmin = zmin) else kde_result(prepared$heights)
  m_HOME <- if (!is.null(prepared)) native_home(z, i, zmin, prepared$order)
  if (is.null(m_HOME)) m_HOME <- metrics_HOME(z, i, zmin)
  c(m_set2, m_rumple, m_vox, m_kde, m_HOME)
}

#' @rdname metrics_sets
#' @export
.metrics_set3 = ~metrics_set3(X,Y,Z,Intensity,ReturnNumber,NumberOfReturns)

