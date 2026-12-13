#' Basic height statistics
#'
#' Summarize the vertical distribution of a point cloud.
#'
#' @param z Numeric point heights in metres, typically normalized heights above ground.
#' @param zmin Optional height cutoff in metres. The default, \code{NA}, uses all
#'   heights. A supplied cutoff retains only heights strictly greater than \code{zmin}.
#' @seealso Use \code{.metrics_basic} as a lidR formula with default arguments.
#' @return A named list with the point count (\code{n}), maximum, minimum and mean
#'   height in metres (\code{zmax}, \code{zmin}, \code{zmean}), sample variance in
#'   squared metres (\code{zvar}), sample standard deviation in metres (\code{zsd}),
#'   coefficient of variation in percent (\code{zcv}), and dimensionless skewness
#'   and kurtosis (\code{zskew}, \code{zkurt}). Skewness and kurtosis use population
#'   central moments. Kurtosis is reported without subtracting three.
#'   An empty selection yields missing values. Undefined ratios can be \code{NaN}
#'   or infinite.
#' @references R implementations of \code{\link[stats]{var}} and \code{\link[stats]{sd}}.
#' @export
#' @examples
#' metrics_basic(c(0, 1, 3, 5), zmin = 1)
#'
#' las <- lidR::readLAS(system.file("extdata", "Megaplot.laz", package = "lidR"))
#' lidR::cloud_metrics(las, .metrics_basic)
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   plots <- sf::st_read(system.file("extdata", "efi_plot.shp", package = "lidR"),
#'                        quiet = TRUE)
#'   lidR::plot_metrics(las, ~metrics_basic(Z, zmin = 2), plots, radius = 11.28)
#' }

metrics_basic <- function(z, zmin=NA) {
  if(!is.na(zmin))  assert_is_a_number(zmin)

  if (is.vector(z, "numeric") && is.vector(zmin) && (is.na(zmin) || is.finite(zmin))) {
    out <- basic_cpp(z, if (is.na(zmin)) NA_real_ else zmin)
    if (!is.null(out)) return(out)
  }
  metrics_basic_legacy(z, zmin)
}

# Evaluate the pinned R definitions when the native basic kernel declines the input.
metrics_basic_legacy <- function(z, zmin) {
  if (!is.na(zmin)) z <- z[z>zmin]
  
  # prepare output 
  out <- list(
    n=NA_integer_,
    zmax=NA_real_,
    zmin = NA_real_,
    zmean = NA_real_, 
    zvar = NA_real_,
    zsd = NA_real_, 
    zcv = NA_real_,
    zskew = NA_real_,
    zkurt = NA_real_
  )
  
  
  if (length(z)!=0) { #check if z is empty

    out$n <- length(z)
    out$zmax <- max(z)
    out$zmin <- min(z) #this is to confirm if any threshold was applied
    out$zmean <- mean(z)
    out$zvar <- stats::var(z)
    out$zsd <- stats::sd(z)
    out$zcv <- out$zsd / out$zmean * 100
    out$zskew <- (sum((z - out$zmean)^3)/out$n)/(sum((z - out$zmean)^2)/out$n)^(3/2)
    out$zkurt <- out$n * sum((z - out$zmean)^4)/(sum((z - out$zmean)^2)^2)
    
  }

  return(out)

  
}

#' @rdname metrics_basic
#' @export
.metrics_basic = ~metrics_basic(Z)

