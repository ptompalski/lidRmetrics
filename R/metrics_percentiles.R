#' Height percentiles
#'
#' Calculate the 1st, every fifth from the 5th to the 95th, and the 99th
#' percentiles of the retained heights.
#'
#' @inheritParams metrics_basic
#' @seealso Use \code{.metrics_percentiles} as a lidR formula with default arguments.
#' @return A named list of heights in metres, in percentile order from
#'   \code{zq1} to \code{zq99}. An empty selection yields missing values.
#'   Missing heights can cause the quantile calculation to fail.
#' @references R's \code{\link[stats]{quantile}}, using its type 7 interpolation.
#' @export
#' @examples
#' metrics_percentiles(c(0, 1, 2, 3, 4), zmin = 0)

metrics_percentiles <- function(z, zmin=NA) {
  
  #check user inputs
  if(!is.na(zmin))  assert_is_a_number(zmin)

  if (native_heights(z, zmin)) {
    out <- height_statistics(z, zmin, "percentiles")
    if (!is.null(out)) return(out)
  }

  if (!is.na(zmin)) z <- z[z>zmin]
  
  zq <- as.list(stats::quantile(z, unname(height_probabilities)))
  names(zq) <- names(height_probabilities)
  
  return(zq)
}


#' @rdname metrics_percentiles
#' @export
.metrics_percentiles = ~metrics_percentiles(Z)
