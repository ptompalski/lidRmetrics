#' Interval metrics
#'
#' Compute the percentage of points falling within user-defined height
#' intervals. 
#'
#' @inheritParams metrics_basic
#' @param zintervals Numeric, strictly increasing. Interior breakpoints for
#'   height intervals in metres. The default is \code{c(0, 0.15, 2, 5, 10, 20, 30)}.
#'   The full set of breaks used is \code{c(-Inf, zintervals, Inf)}, producing:
#'   \itemize{
#'     \item a "below" bin: \code{(-Inf, zintervals[1])}
#'     \item interior bins: \code{[zintervals[i], zintervals[i+1])}
#'     \item an "above" bin: \code{[zintervals[length(zintervals)], Inf)}
#'   }
#'   With \code{right = FALSE}, bins include their left boundaries and exclude
#'   their right boundaries, subject to histogram boundary tolerance.
#' @param right Logical, default \code{FALSE}. Controls whether intervals are
#'   right-closed (\code{TRUE}) or right-open (\code{FALSE}).
#'
#' @details
#' Counts follow the binning used by:
#' \preformatted{
#'   breaks <- c(-Inf, zintervals, Inf)
#'   hist(z, breaks = breaks, plot = FALSE, right = FALSE, include.lowest = FALSE)
#' }
#' Using `right = FALSE` enforces left-closed, right-open bins (`[a,b)`),
#' which guarantees, for example, that `0` is included in `[0, next)` rather
#' than the "below" bin. Proportions are the counts divided by the number of
#' points remaining after optional `zmin` filtering, multiplied by 100.
#' Non-finite values do not contribute to the bin counts.
#'
#' Output names follow:
#' \itemize{
#'   \item \code{pz_below_<first>} for the below bin
#'   \item \code{pz_<a>-<b>} for each interior \code{[a,b)} bin
#'   \item \code{pz_above_<last>} for the above bin
#' }
#'
#' @return A named list of percentages for each interval. If there are no
#'   retained points, the percentages are zero.
#' @references \code{\link[graphics]{hist}} for bin closure and boundary tolerance.
#' @seealso Use \code{.metrics_interval} as a lidR formula with default arguments.
#' @export
#'
#' @examples
#' metrics_interval(c(-1, 0, 1, 2, 3), zintervals = c(0, 2))
#' metrics_interval(c(-1, 0, 1, 2, 3), zintervals = c(0, 2), right = TRUE)
metrics_interval <- function(
    z,
    zintervals = c(0, 0.15, 2, 5, 10, 20, 30),
    zmin = NA_real_,
    right = FALSE
) {
  # --- input checks ---
  stopifnot(is.numeric(z), is.numeric(zintervals))
  if (!any(is.na(zmin))) stopifnot(length(zmin) == 1, is.finite(zmin))
  if (any(zintervals < 0)) stop("All 'zintervals' must be non-negative.")
  if (is.unsorted(zintervals, strictly = TRUE)) {
    stop("'zintervals' must be strictly increasing.")
  }
  
  # optional lower cutoff (strictly greater than zmin)
  if (!is.na(zmin)) z <- z[z > zmin]
  
  k <- length(zintervals)
  names_vec <- interval_metric_names(zintervals)
  if (length(z) == 0L) {
    return(as.list(stats::setNames(numeric(length(names_vec)), names_vec)))
  }

  brks <- c(-Inf, zintervals, Inf)
  z_prop <- NULL
  if (k > 0L && k < .Machine$integer.max - 1L && length(z) <= .Machine$integer.max &&
      is.vector(z, "numeric") && is.vector(zintervals, "numeric") &&
      all(is.finite(zintervals)) && is.logical(right) && length(right) == 1L && !is.na(right)) {
    z_prop <- interval_cpp(z, brks, right)
  }
  if (is.null(z_prop)) {
    h <- graphics::hist(z, breaks = brks, plot = FALSE, right = right, include.lowest = FALSE)
    z_prop <- h$counts / length(z) * 100
  }

  names(z_prop) <- names_vec
  
  as.list(z_prop)
}

# Name the below, interior and above bins from their cutpoints in metres.
interval_metric_names <- function(zintervals) {
  k <- length(zintervals)
  c(paste0("pz_below_", zintervals[1]),
    if (k != 1L) paste0("pz_", zintervals[-k], "-", zintervals[-1]),
    paste0("pz_above_", zintervals[k]))
}

#' @rdname metrics_interval
#' @export
.metrics_interval = ~metrics_interval(Z)


