

#' Height of median energy (HOME)
#' 
#' The function provided here aims to mimic the HOME metric, which is a metric typically used with full-waveform lidar. 
#' HOME is calculated by identifying an elevation that splits the total intensity into two equal parts. Function is based
#' on a similar metric implemented in LAStools.
#' 
#' @inheritParams metrics_basic
#' @param i Intensity 
#' @return Height of median energy
#' @export
#' 
#' @examples
#' library(lidR)
#' library(lidRmetrics)
#' LASfile <- system.file("extdata", "Megaplot.laz", package="lidR")
#' las <- readLAS(LASfile, select = "*", filter = "-keep_random_fraction 0.5")
#' 
#' m1 <- cloud_metrics(las, ~metrics_HOME(z = Z, i = Intensity))
#' 
#' m2 <- grid_metrics(las, ~metrics_HOME(z = Z, i = Intensity), res = 20)

metrics_HOME <- function(z, i, zmin=NA) {
  if(!is.na(zmin))  assert_is_a_number(zmin)

  out <- native_home(z, i, zmin)
  if (!is.null(out)) return(out)
  metrics_HOME_legacy(z, i, zmin)
}

native_home <- function(z, i, zmin, order = NULL) {
  if (is.vector(z, "numeric") && is.vector(i, "numeric") &&
      length(z) == length(i) && is.vector(zmin) && (is.na(zmin) || is.finite(zmin))) {
    home_cpp(z, i, if (is.na(zmin)) NA_real_ else zmin, order)
  }
}

metrics_HOME_legacy <- function(z, i, zmin) {
  D <- data.frame(z, i)
  
  if (!is.na(zmin)) {
    D <- dplyr::filter(D, z > zmin)
  }
  
  D <- dplyr::arrange(D, z) %>%
    dplyr::mutate(int_csum1 = cumsum(i)) %>%
    dplyr::arrange(-z) %>%
    dplyr::mutate(int_csum2 = cumsum(i)) %>%
    dplyr::mutate(delta_int_csum = abs(int_csum1 - int_csum2))
  
  return(list(HOME = D[which.min(D$delta_int_csum),"z"]))

}


#' @rdname metrics_HOME
#' @export
.metrics_HOME = ~metrics_HOME(Z, Intensity)
