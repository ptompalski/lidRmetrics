#' Sample L-moments and ratios
#'
#' Compute the first four sample L-moments of the retained heights.
#'
#' @inheritParams metrics_basic
#' @seealso Use \code{.metrics_Lmoments} as a lidR formula with default arguments.
#' @return A named list with \code{L1} through \code{L4} in metres and the
#'   dimensionless ratios \code{Lskew} (L3/L2), \code{Lkurt} (L4/L2) and
#'   \code{Lcoefvar} (L2/L1). An empty selection yields missing values.
#'   Other short samples follow \code{Lmoments::Lmoments()} conventions.
#'   Ratios with zero denominators may be non-finite.
#' @details Requires the optional Lmoments package.
#' @references Hosking, J. R. M. (1990). L-moments: analysis and estimation of
#'   distributions using linear combinations of order statistics. Journal of the
#'   Royal Statistical Society B, 52, 105–124.
#'   \doi{10.1111/j.2517-6161.1990.tb01775.x}.
#' @export
#' @examples
#' if (requireNamespace("Lmoments", quietly = TRUE)) {
#'   metrics_Lmoments(c(0, 1, 2, 4, 8))
#' }

metrics_Lmoments <- function(z, zmin=NA) {
  
  #check user inputs
  if(!is.na(zmin))  assert_is_a_number(zmin)
  
  require_lmoments()
  if (native_heights(z, zmin)) {
    out <- height_statistics(z, zmin, "Lmoments")
    if (!is.null(out)) return(out)
  }
  metrics_Lmoments_legacy(z, zmin)
}

# Keep the historical optional dependency check for standalone and set calls.
require_lmoments <- function() {
  if (!requireNamespace("Lmoments", quietly = TRUE)) {
    stop("Package \"Lmoments\" is required to run metrics_Lmoments().",
         call. = FALSE)
  }
}

# Delegate unsupported samples to Lmoments and retain the four-moment output schema.
metrics_Lmoments_legacy <- function(z, zmin) {
  # Lmoments - code from Murray Woods. Modified.
  if (!is.na(zmin)) z <- z[z>zmin]
  
  lmom_temp <- list(L1 = as.numeric(NA), L2 = as.numeric(NA), L3 = as.numeric(NA), L4 = as.numeric(NA),
                    Lskew = as.numeric(NA), Lkurt = as.numeric(NA), Lcoefvar = as.numeric(NA))
  
  if (length(z) >= 1) {
    
    lmom <- as.numeric(Lmoments::Lmoments(z))
    
    # an error occurs in some cases and Lmoments are not calcualted or only some are calculated
    # Code below is to check the output of the Lmoments and store it only if 4 values are present
    
    if(length(lmom)==4) {
      names(lmom) <- paste0("L",1:4)
      
      #calculate Lmoments ratios:
      Lskew = lmom[3] / lmom[2]
      Lkurt = lmom[4] / lmom[2]
      Lcoefvar = lmom[2] / lmom[1]
      
      lmom <- as.list(lmom)
      
      lmom[["Lskew"]] <- as.numeric(Lskew)
      lmom[["Lkurt"]] <- as.numeric(Lkurt)
      lmom[["Lcoefvar"]] <- as.numeric(Lcoefvar)
      
    } else {
      lmom <- lmom_temp
    }
  } else {
    lmom <- lmom_temp
  }
  return(lmom)
}


#' @rdname metrics_Lmoments
#' @export
.metrics_Lmoments = ~metrics_Lmoments(Z)
