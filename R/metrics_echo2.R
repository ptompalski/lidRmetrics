#' Counts by return number
#'
#' Tabulate points by their actual return position within the pulse.
#'
#' @param ReturnNumber Numeric vector of return positions, starting at 1.
#' @param KeepReturns Numeric return numbers to report, sorted in increasing
#'   order. The default is \code{c(1, 2, 3, 4)}. Use \code{NULL} for observed
#'   categories. Requested labels must be in the range 1 to 10.
#' @param z Optional point heights in metres. The default, \code{NULL}, supplies no heights.
#' @inheritParams metrics_basic
#' @seealso Use \code{.metrics_echo2} as a lidR formula with default arguments.
#' @return A named list of counts, \code{n_return_<number>}. Requested
#'   categories that are absent have \code{NA} counts.
#' @details If only returns 1 and 3 occur, \code{n_return_3} gives the
#'   third-return count and \code{n_return_2} is \code{NA}. Missing return numbers
#'   are omitted. If no return numbers can be reported, the function errors.
#'   Supplying a cutoff without heights produces a warning and leaves counts
#'   unfiltered.
#' @references ASPRS, LAS specification, point data record field
#'   \emph{Return Number}. \url{https://github.com/ASPRSorg/LAS}.
#' @export
#' @examples
#' metrics_echo2(c(1L, 3L, 3L))
#' metrics_echo2(c(1L, 3L, 3L), KeepReturns = NULL)

metrics_echo2 <- function(ReturnNumber, KeepReturns=c(1,2,3,4), z=NULL, zmin=NA) {
  
  #check user inputs
  if(!is.na(zmin))  assert_is_a_number(zmin)
  
  if(!is.null(KeepReturns)) {
    assert_all_are_positive(KeepReturns)
    assert_all_are_in_closed_range(KeepReturns, 1, 10) #allowed values of returns. Protects against users entering crazy numbers
  }
  
  #check z and zmin
  if (!is.na(zmin) & is.null(z)) {warning("Both z and zmin parameters are required to apply zmin filter. zmin threshold not applied.")}
  
  #filter z values based on zmin (if provided)
  if (!is.na(zmin) & !is.null(z))  {
    zfilter <- z>zmin
    ReturnNumber <- ReturnNumber[zfilter]
  }
  
  numeric_returns <- is.vector(ReturnNumber, "numeric")
  counts <- NULL
  if (numeric_returns && length(ReturnNumber) <= .Machine$integer.max) {
    counts <- return_counts_cpp(ReturnNumber)
  }

  if (!is.null(counts)) {
    observed <- which(counts > 0L)
    labels <- observed - 1L
    counts <- counts[observed]
  } else if (numeric_returns) {
    labels <- sort(unique(ReturnNumber), na.last = NA)
    counts <- tabulate(match(ReturnNumber, labels), nbins = length(labels))
  } else {
    counts <- table(ReturnNumber)
    labels <- names(counts)
    counts <- as.vector(counts)
  }

  if (!is.null(KeepReturns)) {
    KeepReturns <- sort(KeepReturns)
    counts <- counts[match(KeepReturns, labels)]
    labels <- KeepReturns
  }
  if (!length(labels)) stop("No return numbers to report.", call. = FALSE)
  stats::setNames(as.list(counts), paste0("n_return_", labels))
}


#' @rdname metrics_echo2
#' @export
.metrics_echo2 = ~metrics_echo2(ReturnNumber)
