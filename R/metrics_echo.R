#' Counts, percentages and ratios by echo class
#'
#' Classify valid points by position in their pulse and by the number of
#' returns in their pulse.
#'
#' @param ReturnNumber Numeric vector of return positions, starting at 1.
#' @param NumberOfReturns Numeric vector giving the total returns for each point's pulse.
#' @param z Optional point heights in metres. The default, \code{NULL}, supplies no heights.
#' @inheritParams metrics_basic
#' @seealso Use \code{.metrics_echo} as a lidR formula with default arguments.
#' @return A named list with counts prefixed by \code{n_} and percentages
#'   prefixed by \code{p_} for first, intermediate, last, single and multiple
#'   returns. The intermediate percentage retains the name
#'   \code{p_intermidiate}. The three ratios are \code{ratio_last_first},
#'   \code{ratio_intermediate_first} and \code{ratio_multiple_single}.
#' @details A first return has position 1. Last returns have position equal
#'   to their pulse total and exclude single returns. Intermediate returns
#'   fall between the first and last. Single and multiple return categories
#'   use the pulse total. Percentages use the count of valid records after
#'   height filtering. Records with non-positive numbers or a return position
#'   beyond the pulse total are excluded. Empty input gives missing values.
#'   If all records are invalid, percentages are \code{NaN}. A ratio with
#'   a zero denominator is \code{NA}. A cutoff supplied without heights
#'   generates a warning and leaves counts unfiltered.
#' @references ASPRS, LAS specification, point data record fields
#'   \emph{Return Number} and \emph{Number of Returns}.
#'   \url{https://github.com/ASPRSorg/LAS}.
#' @export
#' @examples
#' metrics_echo(c(1L, 1L, 2L, 3L), c(1L, 3L, 3L, 3L))

metrics_echo <- function(ReturnNumber, NumberOfReturns, z=NULL, zmin=NA) {
  
  #check user inputs
  if(!is.na(zmin))  assert_is_a_number(zmin)
  
  if (!is.na(zmin) & is.null(z)) {warning("Both z and zmin parameters are required to apply zmin filter. zmin threshold not applied.")}
  
  if (!is.na(zmin) & !is.null(z))  {
    
    zfilter <- z>zmin
    ReturnNumber <- ReturnNumber[zfilter]
    NumberOfReturns <- NumberOfReturns[zfilter]
    
  }
  
  if (is.vector(ReturnNumber, "numeric") && is.vector(NumberOfReturns, "numeric") &&
      length(ReturnNumber) == length(NumberOfReturns) &&
      length(ReturnNumber) <= .Machine$integer.max) {
    out <- echo_cpp(ReturnNumber, NumberOfReturns)
    if (!is.null(out)) return(out)
  }

  # prepare output 
  out <- list(n_first = NA_integer_,
              n_intermediate = NA_integer_,
              n_last = NA_integer_,
              n_single = NA_integer_,
              n_multiple = NA_integer_,
              p_first = NA_real_, 
              p_intermidiate = NA_real_, 
              p_last = NA_real_, 
              p_single = NA_real_, 
              p_multiple = NA_real_,
              ratio_last_first = NA_real_,
              ratio_intermediate_first = NA_real_,
              ratio_multiple_single = NA_real_)
  
  if (length(ReturnNumber)!=0 & length(NumberOfReturns)!=0) { #check if empty
    
    filter <- ReturnNumber > 0 & NumberOfReturns > 0 & ReturnNumber <= NumberOfReturns
    ReturnNumber <- ReturnNumber[filter]
    NumberOfReturns <- NumberOfReturns[filter]
    
    n = length(ReturnNumber)
    
    n_first <- sum(ReturnNumber == 1)
    p_first <- n_first / n * 100
    
    n_intermediate <- sum(ReturnNumber > 1 & ReturnNumber < NumberOfReturns)
    p_intermediate <- n_intermediate / n * 100
    
    n_last <- sum(ReturnNumber == NumberOfReturns & ReturnNumber > 1)
    p_last <- n_last / n * 100
    
    
    #single/multiple
    n_single <- sum(NumberOfReturns==1)
    p_single <- n_single / n * 100
    
    n_multiple <- sum(NumberOfReturns > 1)
    p_multiple <- n_multiple / n * 100
    
    #ratios
    if(n_first>0)  {ratio_last_first = n_last / n_first } else ratio_last_first=NA_real_
    if(n_first>0) {ratio_intermediate_first = n_intermediate / n_first} else ratio_intermediate_first = NA_real_
    if(n_single>0) {ratio_multiple_single = n_multiple / n_single} else ratio_multiple_single=NA_real_
    
    out <- list(n_first = n_first,
                n_intermediate = n_intermediate,
                n_last = n_last,
                n_single = n_single,
                n_multiple = n_multiple,
                p_first = p_first, 
                p_intermidiate = p_intermediate, 
                p_last = p_last, 
                p_single = p_single, 
                p_multiple = p_multiple,
                ratio_last_first = ratio_last_first,
                ratio_intermediate_first = ratio_intermediate_first,
                ratio_multiple_single = ratio_multiple_single)
  }
  
  return(out)
}

#' @rdname metrics_echo
#' @export
.metrics_echo = ~metrics_echo(ReturnNumber, NumberOfReturns)
