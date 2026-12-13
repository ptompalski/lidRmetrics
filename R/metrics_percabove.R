#' Percent of points above height thresholds
#'
#' Count the retained points strictly above their mean height and above each
#' requested height threshold.
#'
#' @inheritParams metrics_basic
#' @param threshold Numeric vector of positive thresholds in metres.
#'   The default thresholds are 2 and 5 metres.
#' @seealso Use \code{.metrics_percabove} as a lidR formula with default arguments.
#' @return A named list of percentages over the retained points.
#'   \code{pzabovemean} is followed by one \code{pzabove<threshold>} per
#'   threshold in input order. An empty selection has a zero denominator
#'   and yields \code{NaN}.
#' @references The package's threshold-count definition uses strict
#'   greater-than comparisons, as in lidR's point-count metrics.
#'   See \code{\link[lidR]{stdmetrics}}.
#' @export
#' @examples
#' metrics_percabove(c(0, 2, 3, 5, 8), threshold = c(2, 5))

metrics_percabove <- function(z, threshold = c(2,5), zmin=NA) {
  
  #check user inputs
  if(!is.na(zmin))  assert_is_a_number(zmin)
  assert_all_are_positive(threshold)

  if (native_heights(z, zmin) && native_height_thresholds(threshold)) {
    out <- height_statistics(z, zmin, "percabove", threshold)
    if (!is.null(out)) return(out)
  }

  if (!is.na(zmin)) z <- z[z>zmin]
  
  n <- length(z)
  
  pzabovex <- lapply(threshold, function(x) {
    lidR:::fast_countover(z, x)/n * 100
  })
  names(pzabovex) <- paste0("pzabove", threshold)
  
  pzabovemean <- lidR:::fast_countover(z, mean(z))/n * 100
  
  return(c(
    list(pzabovemean = pzabovemean),
    pzabovex
    ))
  
}


#' @rdname metrics_percabove
#' @export
.metrics_percabove = ~metrics_percabove(Z)
