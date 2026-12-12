#' Pre-defined sets of metrics
#' 
#' Pre-defined sets of point cloud metrics composed of different metrics_* functions available in the package. 
#' 
#' @details The three pre-defined sets of metrics include different number of the metrics_* functions and are provided 
#' to conventiently compute most of the metrics commonly used at the same time.
#' \describe{
#'   \item{\code{metrics_set1()}}{Included metrics: \code{metrics_basic()}, \code{metrics_percentiles()},  
#'   \code{metrics_percabove()}, \code{metrics_dispersion()},  \code{metrics_canopydensity()}, 
#'   \code{metrics_Lmoments()}, \code{metrics_lad()}, \code{metrics_interval()}.}
#'   \item{\code{metrics_set2()}}{Included metrics: All metrics in \code{metrics_set1()}, \code{metrics_echo()}, and \code{metrics_echo2()}.}
#'   \item{\code{metrics_set3()}}{Included metrics: All metrics in \code{metrics_set2()}, \code{metrics_kde()}, 
#'    \code{metrics_HOME()}, \code{metrics_rumple()},  \code{metrics_voxels()}}
#' }
#' Currently no set includes \code{metrics_texture()}.
#' 
#' 
#' @inheritParams metrics_echo
#' @inheritParams metrics_HOME
#' @param x,y,z X, Y, Z coordinates of the point cloud
#' @param zmin Minimum height. If set, heights below are ignored in calculations.
#' @param threshold Threshold height(s). See \link[=metrics_percabove]{metrics_percabove}.
#' @param dz layer thickness to use when calculating entropy and VCI.
#' @param interval_count Number of intervals used to divide the point height distribution. See \link[=metrics_canopydensity]{metrics_canopydensity}.
#' @param zintervals Height intervals. See \link[=metrics_interval]{metrics_interval}.
#' @inheritParams metrics_echo2
#' @param pixel_size pixel size for calculating rumple index
#' @param vox_size voxel size for calculating voxel metrics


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
  c(metrics_set1(z, zmin, threshold, dz, interval_count, zintervals),
    metrics_echo(ReturnNumber, NumberOfReturns, z, zmin),
    metrics_echo2(ReturnNumber, KeepReturns, z, zmin))
}

native_metric_set <- function(z, zmin, threshold, dz, interval_count, zintervals,
                              include_returns = FALSE, returns = NULL, totals = NULL,
                              keep = NULL) {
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
                        seq, lad_breaks, returns, totals, keep)
  if (!is.null(out)) require_lmoments()
  out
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
  
  m_set1    <- metrics_set1(z = z, zmin = zmin, threshold = threshold, dz = dz, interval_count = interval_count, zintervals = zintervals)
  
  m_echo    <- metrics_echo(ReturnNumber = ReturnNumber, NumberOfReturns = NumberOfReturns, z = z, zmin = zmin)
  m_echo2   <- metrics_echo2(ReturnNumber = ReturnNumber, KeepReturns = KeepReturns, z=z, zmin=zmin)
  
  m_rumple  <- metrics_rumple(x = x, y = y, z = z, pixel_size = pixel_size)
  m_vox     <- metrics_voxels(x = x, y = y, z = z, vox_size = vox_size, zmin = zmin)
  m_kde     <- metrics_kde(z = z, zmin = zmin)
  m_HOME    <- metrics_HOME(z = z, i = i, zmin = zmin)
  #m_tex     <- metrics_texture(x = x, y = y, z = z, pixel_size = pixel_size, zmin = zmin)
  
  m <- c(m_set1, m_echo, m_echo2, m_rumple, m_vox, m_kde, m_HOME)
  
  return(m)
  
}

#' @rdname metrics_sets
#' @export
.metrics_set3 = ~metrics_set3(X,Y,Z,Intensity,ReturnNumber,NumberOfReturns)

