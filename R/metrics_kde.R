#' Peaks of the height kernel density estimate
#'
#' Estimate the density of retained heights and detect local maxima on the
#' resulting grid.
#'
#' @inheritParams metrics_basic
#' @param bw Numeric bandwidth in metres. The default is 2.
#' @param npeaks Maximum number of peaks to report. The default is 4.
#' @param ... Additional arguments passed to \code{\link[stats]{density}},
#'   which uses a Gaussian kernel by default.
#' @seealso Use \code{.metrics_kde} as a lidR formula with default arguments.
#' @return A named list with the total number of detected peaks
#'   (\code{kde_peaks_count}), reported peak heights in metres
#'   (\code{kde_peak*_elev}), density values (\code{kde_peak*_value}),
#'   and adjacent height differences in metres (\code{kde_peak*_diff}).
#'   Unused slots have missing values. The count and all slots are missing
#'   for at most two heights. A density curve with no detected peaks
#'   has a zero count.
#' @details When more peaks are detected than requested, the strongest
#'   peaks are retained. Reported peaks are ordered from highest to lowest
#'   elevation. Changes in the signs of successive grid differences determine
#'   peaks, so both edges of a flat maximum can be reported.
#' @references McGaughey, R. J. (2021). FUSION/LDV: Software for LIDAR Data
#'   Analysis and Visualization. \url{http://forsys.cfr.washington.edu/software/fusion/FUSION_manual.pdf}.
#'   See also \code{\link[stats]{density}} for the density estimator.
#' @export
#' @examples
#' metrics_kde(c(1, 1.1, 1.2, 5.2, 5.3, 5.4), bw = 0.5, npeaks = 2)

metrics_kde <- function(z, bw=2, zmin=NA, npeaks=4, ...) {
  
  #check user inputs
  assert_is_a_number(bw)
  assert_is_a_number(npeaks)
  if(!is.na(zmin))  assert_is_a_number(zmin)

  estimate <- function(heights) stats::density(heights, bw = bw, ...)
  if (!is.vector(z, "numeric") || !height_scalar(npeaks) || npeaks < 1L ||
      npeaks > .Machine$integer.max || npeaks != floor(npeaks)) {
    return(kde_legacy(z, zmin, npeaks, estimate))
  }
  if (!is.na(zmin)) z <- z[z > zmin]
  kde_result(z, npeaks, estimate)
}

# Report peaks from already-filtered heights using the supplied R density estimator.
kde_result <- function(z, npeaks = 4L, estimate = function(heights) stats::density(heights, bw = 2)) {
  count <- NA_integer_
  elevation <- value <- rep(NA_real_, npeaks)
  difference <- rep(NA_real_, npeaks - 1L)
  if (length(z) > 2L) {
    d <- estimate(z)
    peaks <- density_peak_indices(d)
    count <- length(peaks)
    if (!count) return(kde_legacy(z, NA, npeaks, function(heights) d))
    if (count > npeaks) {
      peaks <- peaks[order(d$y[peaks], decreasing = TRUE)[seq_len(npeaks)]]
    }
    peaks <- peaks[order(d$x[peaks], decreasing = TRUE)]
    reported <- seq_along(peaks)
    elevation[reported] <- d$x[peaks]
    value[reported] <- d$y[peaks]
    difference[seq_len(length(peaks) - 1L)] <- abs(diff(d$x[peaks]))
  }

  peak_names <- paste0("kde_peak", seq_len(npeaks))
  names <- c("kde_peaks_count", paste0(peak_names, "_elev"), paste0(peak_names, "_value"),
             if (npeaks > 1L) paste0(peak_names[-npeaks], "_diff"))
  stats::setNames(c(list(count), as.list(c(elevation, value, difference))), names)
}

# Use the original peak assembly for unsupported input shapes, peak counts or flat curves.
kde_legacy <- function(z, zmin, npeaks, estimate) {
  calc_diff <- ifelse(npeaks >= 2, T, F)
  
  
  #initialize output variables, assign NA
  peaks_count <- NA_integer_
  
  varnames_elev  <- paste0("kde_peak",1:npeaks,"_elev")
  varnames_value <- paste0("kde_peak",1:npeaks,"_value")
  if(calc_diff) varnames_diff  <- paste0("kde_peak",1:(npeaks-1),"_diff")
  
  
  for (i in 1:npeaks) {
    assign(varnames_elev[i], NA_real_)
    assign(varnames_value[i], NA_real_)
  }
  if(calc_diff) {
    for (i in 1:(npeaks-1)) {
      assign(varnames_diff[i], NA_real_)
    }
  }
  
  
  #filter z if zmin
  if (!is.na(zmin)) z <- z[z>zmin]
  
  
  if (length(z) > 2) {
    
    d <- estimate(z)
    
    peaks <- get_peaks(d)
    
    # peaks <- peaks[order(peaks$x, decreasing = T),]
    
    peaks_count <- nrow(peaks)
    
    
    # if more peaks are detected than npeaks then
    # filter peaks based on their density value (aka "strengh")
    # and keep the strongest ones
    
    if (peaks_count > npeaks) {
      
      peaks <- peaks[order(peaks$y, decreasing = T),] #sort by density value
      peaks <- peaks[1:npeaks,]
      
    }
    
    #assign peak location (x) and value (y) to each of the initialized vars, 
    #but only up to peaks count
    #compare npeaks with peaks_count
    #use whichever is smaller
    
    calc_reported_peaks <- min(peaks_count, npeaks)
    
    peaks <- peaks[order(peaks$x, decreasing = T),] #sort by elevation to report peaks from top to bottom
    
    for (j in 1:calc_reported_peaks) {
      assign(varnames_elev[j], peaks$x[j])
      assign(varnames_value[j], peaks$y[j])
    }
    
    
    if(calc_diff & calc_reported_peaks >= 2) {
      # calculate distance between peaks
      peaks_diff <- abs(diff(peaks$x))
      
      for (j in 1:length(peaks_diff)) {
        assign(varnames_diff[j], peaks_diff[j])
      }
    }
    
    
  }
  
  out1 <- out2 <- list()
  
  for (i in 1:npeaks) {
    out1[[i]] <- get(varnames_elev[i])
    out2[[i]] <- get(varnames_value[i])
  }
  
  names(out1) <- varnames_elev
  names(out2) <- varnames_value
  
  out <- list(kde_peaks_count = peaks_count)
  
  out <- c(out, out1, out2)
  
  if(calc_diff) {
    out3 <- list()
    
    for (i in 1:(npeaks-1)) {
      out3[[i]] <- get(varnames_diff[i])
    }
    
    names(out3) <- varnames_diff
    
    out <- c(out, out3)
  }
  
  return(out)
}





# Detect drops in the slope sign, including edges of plateaus.
# https://stackoverflow.com/questions/58785930/r-find-maximum-of-density-plot
density_peak_indices <- function(d) {
  which(diff(sign(diff(d$y))) < 0) + 1L
}

# Build the legacy peak table from the same extrema indices as the default path.
get_peaks <- function(d) {
  i <- density_peak_indices(d)
  data.frame(x = d$x[i], y = d$y[i])
}



#' @rdname metrics_kde
#' @export
.metrics_kde = ~metrics_kde(Z)
