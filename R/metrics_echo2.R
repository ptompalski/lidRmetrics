

#' Number of points by return number
#' 
#' Calculates the number of points by each return number.
#' 
#' 
#' @param ReturnNumber return number
#' @param KeepReturns Numeric return numbers to include, default \code{1:4}.
#'   Use \code{NULL} to report the categories in the input.
#' @inheritParams metrics_basic
#'
#' @details Output names use the actual return number. For example, when
#' only returns 1 and 3 occur, \code{n_return_3} contains the third-return
#' count and the default \code{n_return_2} is \code{NA}. Requested return
#' numbers absent from the input are reported as \code{NA}.
#' 
#' @return A list. Number of points by each return number.
#' 
#' @export
#' 
#' @examples
#' library(lidR)
#' library(lidRmetrics)
#' LASfile <- system.file("extdata", "Megaplot.laz", package="lidR")
#' las <- readLAS(LASfile, select = "*", filter = "-keep_random_fraction 0.5")
#' 
#' m1 <- cloud_metrics(las, ~metrics_echo2(ReturnNumber=ReturnNumber))
#' 
#' #include only returns 1 and 3
#' m2 <- pixel_metrics(las, ~metrics_echo2(ReturnNumber=ReturnNumber, KeepReturns=c(1,3)), res = 20)
#' 
#' #request returns 1 through 5, including NA for absent returns
#' m3 <- pixel_metrics(las, ~metrics_echo2(ReturnNumber=ReturnNumber, KeepReturns=1:5, z=Z, zmin=2), res = 20)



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
