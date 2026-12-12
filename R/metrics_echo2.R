

#' Number of points by return number
#' 
#' Calculates the number of points by each return number.
#' 
#' 
#' @param ReturnNumber return number
#' @param KeepReturns Numeric positions to include, default \code{1:4}.
#'   Use \code{NULL} to report all observed categories.
#' @inheritParams metrics_basic
#'
#' @details The historical output uses positions in the sorted observed
#' categories. For example, if only returns 1 and 3 occur, their counts
#' appear as \code{n_return_1} and \code{n_return_2}. Requested positions
#' beyond the observed categories are reported as \code{NA}.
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
#' #request five categories, including NA for absent positions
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
  
  if (is.vector(ReturnNumber, "numeric") && length(ReturnNumber) <= .Machine$integer.max &&
      (is.null(KeepReturns) || (is.vector(KeepReturns, "numeric") && length(KeepReturns)))) {
    # Table factor positions are the historical output labels.
    counts <- return_counts_cpp(ReturnNumber)
    if (!is.null(counts) && (length(counts) || !is.null(KeepReturns))) {
      positions <- if (is.null(KeepReturns)) seq_along(counts) else sort(KeepReturns)
      out <- as.list(counts[match(positions, seq_along(counts))])
      names(out) <- paste0("n_return_", positions)
      return(out)
    }
  }

  #main part of the function - calculate point counts by ReturnNumber
  PointCounts <- as.data.frame(table(ReturnNumber))
  PointCounts$ReturnNumber <- as.numeric(PointCounts$ReturnNumber)
  
  #if MaxReturnnumber is provided, then limit/extend the output to match it
  if(!is.null(KeepReturns)) {
    # if KeepReturns is not null
    PointCounts_max <- data.frame(ReturnNumber=KeepReturns)
    
    #merge
    PointCounts <- merge(PointCounts, PointCounts_max, by="ReturnNumber", all.y = T)
  }
  
  PointCounts$ReturnNumber <- paste0("n_return_",PointCounts$ReturnNumber)
  
  #format output
  PointCounts.list <- as.list(PointCounts$Freq)
  names(PointCounts.list) <- PointCounts$ReturnNumber
  
  return(PointCounts.list)
  
}


#' @rdname metrics_echo2
#' @export
.metrics_echo2 = ~metrics_echo2(ReturnNumber)
