#' Cumulative canopy density
#'
#' Divide the retained height range into equal-width intervals.
#'
#' @inheritParams metrics_basic
#' @param interval_count Number of intervals. The default is 10.
#' @seealso Use \code{.metrics_canopydensity} as a lidR formula with default arguments.
#' @return A named list of cumulative percentages, \code{zpcum1} through
#'   \code{zpcum<interval_count - 1>}. An empty selection yields \code{NA} values.
#'   A constant-height selection yields zeros.
#' @details For non-constant heights, points at the minimum are excluded from
#'   both the counts and denominator. Bins are left-closed. Heights at the maximum
#'   contribute to the denominator.
#' @references Woods, M., Lim, K. and Treitz, P. (2008).
#'   Predicting forest stand variables from LiDAR data in the Great Lakes -
#'   St. Lawrence forest of Ontario. The Forestry Chronicle, 84, 827–839.
#'   \doi{10.5558/tfc84827-6}.
#' @export
#' @examples
#' metrics_canopydensity(c(0, 1, 2, 3, 4), interval_count = 2)

metrics_canopydensity <- function(z, interval_count=10, zmin=NA) { #after Woods et al 2008  https://doi.org/10.5558/tfc84827-6
  
  #check user inputs
  assert_is_a_number(interval_count)
  assert_is_positive(interval_count)
  if(!is.na(zmin))  assert_is_a_number(zmin)

  if (native_heights(z, zmin) && native_height_intervals(interval_count)) {
    out <- height_statistics(z, zmin, "canopydensity", interval_count = interval_count)
    if (!is.null(out)) return(out)
  }

  if (!is.na(zmin)) z <- z[z>zmin]
  
  # prepare output 
  out <- sapply(paste0("zpcum", 1:(interval_count-1)),function(x) NULL)
  out <- lapply(out, function(x) NA_real_)
  
  if (length(z)!=0) { #check if z is empty
    
    zmax <- max(z)
    zminimum <- min(z)
    
    if (zmax <= zminimum) {
      d <- as.list(rep(0, interval_count-1))
    }
    else {
      breaks <- seq(zminimum, zmax, (zmax - zminimum)/interval_count)
      d <- findInterval(z[z > zminimum], breaks)
      d <- lidR:::fast_table(d, interval_count)
      d <- d/sum(d) * 100
      d <- cumsum(d)[1:(interval_count-1)]
      d <- as.list(d)
    }
    names(d) <- paste0("zpcum", 1:(interval_count-1))
    out <- d
  }
  
  return(out)
  
}


#' @rdname metrics_canopydensity
#' @export
.metrics_canopydensity = ~metrics_canopydensity(Z)
