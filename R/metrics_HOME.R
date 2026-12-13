#' Height of median energy (HOME)
#'
#' Estimate the discrete-return analogue of the full-waveform height of median energy.
#'
#' @inheritParams metrics_basic
#' @param i Numeric intensity for each height, in the input sensor's intensity units.
#' @seealso Use \code{.metrics_HOME} as a lidR formula with default arguments.
#' @return A list with \code{HOME}, a selected height in metres. An empty
#'   selection yields a zero-length height vector.
#' @details The function compares inclusive intensity sums from the bottom and
#'   the top and selects the height with the smallest absolute difference.
#'   Search proceeds in descending height order, preserving input order within
#'   tied heights. The first minimum wins.
#' @references Drake, J. B. et al. (2002). Estimation of tropical forest structural
#'   characteristics using large-footprint lidar. Remote Sensing of Environment,
#'   79, 305–319. \doi{10.1016/S0034-4257(01)00281-4}.
#'   The discrete-return approach was adapted from LAStools.
#' @export
#' @examples
#' metrics_HOME(c(1, 3, 5), c(4, 8, 4))

metrics_HOME <- function(z, i, zmin=NA) {
  if(!is.na(zmin))  assert_is_a_number(zmin)

  out <- native_home(z, i, zmin)
  if (!is.null(out)) return(out)
  metrics_HOME_legacy(z, i, zmin)
}

# Dispatch matching height and intensity vectors.
# Set 3 may supply sorted, zero-based indices.
native_home <- function(z, i, zmin, order = NULL) {
  if (is.vector(z, "numeric") && is.vector(i, "numeric") &&
      length(z) == length(i) && is.vector(zmin) && (is.na(zmin) || is.finite(zmin))) {
    home_cpp(z, i, if (is.na(zmin)) NA_real_ else zmin, order)
  }
}

# Apply the original inclusive cumulative sums with dplyr's stable sorting and filtering.
metrics_HOME_legacy <- function(z, i, zmin) {
  D <- data.frame(z, i)
  
  if (!is.na(zmin)) {
    D <- dplyr::filter(D, z > zmin)
  }
  
  D <- dplyr::arrange(D, z) %>%
    dplyr::mutate(int_csum1 = cumsum(i)) %>%
    dplyr::arrange(-z) %>%
    dplyr::mutate(int_csum2 = cumsum(i)) %>%
    dplyr::mutate(delta_int_csum = abs(int_csum1 - int_csum2))
  
  return(list(HOME = D[which.min(D$delta_int_csum),"z"]))

}


#' @rdname metrics_HOME
#' @export
.metrics_HOME = ~metrics_HOME(Z, Intensity)
