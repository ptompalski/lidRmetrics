#' Leaf area density metrics
#'
#' Summarize the leaf area density (LAD) profile estimated from point heights.
#'
#' @inheritParams metrics_basic
#' @param dz Layer thickness in metres. The default is 1.
#' @param k Extinction coefficient. The default is 0.5.
#' @param z0 Lower limit for the profile in metres. The default is 2.
#' @seealso Use \code{.metrics_lad} as a lidR formula with default arguments.
#' @return A named list containing the minimum, maximum, mean and sum of
#'   layer LAD values (\code{lad_min}, \code{lad_max}, \code{lad_mean}, \code{lad_sum})
#'   and the coefficient of variation (\code{lad_cv}, a fraction). LAD has
#'   units of leaf area per unit volume. The sum adds layer densities directly.
#'   Selections with at most two points yield missing values. With no usable
#'   layers, the result follows the empty or missing profile conventions of
#'   the implementation.
#' @references \code{\link[lidR]{LAD}} describes the profile, including its
#'   extinction coefficient and method references.
#' @export
#' @examples
#' metrics_lad(c(0, 1, 2, 3, 4, 5, 6))

metrics_lad <- function(z, zmin=NA, dz = 1, k = 0.5, z0 = 2) {
  
  #check user inputs
  if(!is.na(zmin))  assert_is_a_number(zmin)
  assert_is_a_number(dz)
  assert_is_a_number(k)
  assert_is_a_number(z0)
  
  
  if (!is.na(zmin)) z <- z[z>zmin]

  if (length(z) > 2L && length(z) <= .Machine$integer.max && is.vector(z, "numeric") &&
      height_scalar(dz) && dz > 0 && height_scalar(k) && k > 0 && height_scalar(z0)) {
    extinction <- as.double(k) * dz
    if (is.finite(extinction) && extinction > 0 &&
        !(is.integer(k) && is.integer(dz) && extinction > .Machine$integer.max)) {
      out <- lad_cpp(z, dz, extinction, z0, lad_breaks)
      if (!is.null(out)) return(out)
    }
  }
  
  lad_max <- lad_mean <- lad_cv <- lad_min <- lad_sum <- NA_real_
  
  #custom min and max to protect against Inf
  custom_min <- function(x) {if (length(x)>0) min(x, na.rm = T) else NA_real_}
  custom_max <- function(x) {if (length(x)>0) max(x, na.rm = T) else NA_real_}
  
  if(length(z) > 2) {
    
    ladprofile <- lidR::LAD(z, dz = dz, k = k, z0 = z0)
    
    lad_min <- custom_min(ladprofile$lad)
    lad_max <- custom_max(ladprofile$lad)
    lad_mean <- mean(ladprofile$lad, na.rm = T)
    lad_sd <- stats::sd(ladprofile$lad, na.rm = T)
    lad_cv <- lad_sd / lad_mean
    lad_sum <- sum(ladprofile$lad,na.rm = T)

  }
  
  lad_metrics <- list(
    lad_min = lad_min,
    lad_max = lad_max,
    lad_mean = lad_mean,
    lad_cv = lad_cv,
    lad_sum = lad_sum)
  
  return(lad_metrics)
}

# Match the lidR profile origin and retain R's sequence rounding.
lad_breaks <- function(minimum, maximum, dz = 1, z0 = 2) {
  if (z0 < minimum) z0 <- floor((minimum - z0) / dz) * dz + z0
  if (z0 >= maximum) return(NULL)
  c(-Inf, seq(z0, ceiling((maximum - z0) / dz) * dz + z0, dz))
}

#' @rdname metrics_lad
#' @export
.metrics_lad = ~metrics_lad(Z)


