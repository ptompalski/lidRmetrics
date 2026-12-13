#' Height dispersion and vertical complexity
#'
#' Summarize height spread and the distribution of returns among vertical layers.
#'
#' @inheritParams metrics_basic
#' @param dz Layer thickness in metres for entropy and VCI. The default is 1.
#' @param zmax Upper height limit in metres for VCI. The default, \code{NA},
#'   omits VCI.
#' @seealso Use \code{.metrics_dispersion} as a lidR formula with default arguments.
#' @return A named list with interquartile range (\code{ziqr}), mean absolute
#'   deviation around the mean (\code{zMADmean}), and unscaled median absolute
#'   deviation around the median (\code{zMADmedian}), all in metres. It also
#'   contains the dimensionless canopy relief ratio (\code{CRR}), normalized
#'   entropy (\code{zentropy}) and, when requested, vertical complexity index
#'   (\code{VCI}).
#' @details The canopy relief ratio is (mean - minimum) / (maximum - minimum).
#'   Entropy and VCI use strictly positive heights. Entropy derives its upper
#'   limit from the data and VCI uses \code{zmax}. Empty selections give missing
#'   values. A constant height makes the relief ratio undefined.
#' @references \code{\link[lidR]{entropy}} and \code{\link[lidR]{VCI}} describe
#'   the profile definitions and references.
#' @export
#' @examples
#' metrics_dispersion(c(-1, 0, 1, 2, 3, 5), dz = 1, zmax = 6)

metrics_dispersion <- function(z, dz=1, zmin=NA, zmax=NA) {
  
  #check user inputs
  assert_is_a_number(dz)
  if(!is.na(zmin))  assert_is_a_number(zmin)
  if(!is.na(zmax))  assert_is_positive(zmax)

  if (native_heights(z, zmin) && is.null(names(z)) && height_scalar(dz) && dz > 0 &&
      is.vector(zmax) && (is.na(zmax) || height_scalar(zmax))) {
    out <- height_statistics(z, zmin, "dispersion", dz = dz, zmax = zmax)
    if (!is.null(out)) return(out)
  }

  if (!is.na(zmin)) z <- z[z>zmin]
  
  # prepare output 
  out <- list(
    ziqr=NA_real_,
    zMADmean=NA_real_,
    zMADmedian=NA_real_,
    CRR=NA_real_,
    zentropy=NA_real_
  )
  
  if (length(z)!=0) { #check if z is empty
    
    out$ziqr = stats::IQR(z)
    
    # AAD (Average Absolute Deviation):
    # https://en.wikipedia.org/wiki/Average_absolute_deviation
    
    #MAD around the mean
    out$zMADmean = mean(abs(z - mean(z)))
    
    # MAD around the median - Median absolute deviation (median of the absolute deviations from the data's median)
    out$zMADmedian = stats::median(abs(z - stats::median(z)))
    
    # Canopy relief ratio ((mean - min) / (max – min))
    out$CRR = ((mean(z) - min(z)) / (max(z) - min(z)))
    
  }
  dispersion_profile(out, if (length(z)) z[z > 0] else numeric(), dz, zmax)
}

# Append lidR entropy and optional VCI from strictly positive retained heights.
dispersion_profile <- function(out, positive, dz, zmax) {
  if (!is.na(zmax)) out$VCI <- NA_real_
  if (length(positive)) {
    out$zentropy <- lidR::entropy(positive, dz)
    if (!is.na(zmax)) out$VCI <- lidR::VCI(positive, zmax = zmax, by = dz)
  }
  out
}

#' @rdname metrics_dispersion
#' @export
.metrics_dispersion = ~metrics_dispersion(Z)
