height_probabilities <- c(0.01, seq(0.05, 0.95, 0.05), 0.99)
names(height_probabilities) <- paste0("zq", height_probabilities * 100)

height_scalar <- function(x) {
  is.vector(x, "numeric") && length(x) == 1L && is.finite(x)
}

native_heights <- function(z, zmin) {
  is.vector(z, "numeric") && is.vector(zmin) && length(zmin) == 1L &&
    (is.na(zmin) || height_scalar(zmin))
}

native_height_thresholds <- function(threshold) {
  is.vector(threshold, "numeric") && length(threshold) > 0L &&
    all(is.finite(threshold) & threshold > 0)
}

native_height_intervals <- function(interval_count) {
  height_scalar(interval_count) && interval_count >= 2 &&
    interval_count <= .Machine$integer.max && interval_count == floor(interval_count)
}

height_statistics <- function(z, zmin, family, threshold = numeric(), interval_count = 2L,
                              dz = 1, zmax = NA_real_) {
  probabilities <- if (family %in% c("percentiles", "all")) height_probabilities else numeric()
  if (length(threshold)) {
    threshold <- stats::setNames(as.double(threshold), paste0("pzabove", threshold))
  }
  height_statistics_cpp(z, if (is.na(zmin)) NA_real_ else zmin, family,
                        probabilities, threshold, interval_count, dz,
                        if (is.na(zmax)) NA_real_ else zmax, seq)
}

shared_height_statistics <- function(z, zmin, threshold, dz, interval_count) {
  if (!native_heights(z, zmin) || !is.null(names(z)) ||
      !native_height_thresholds(threshold) || !height_scalar(dz) || dz <= 0 ||
      !native_height_intervals(interval_count)) return(NULL)

  out <- height_statistics(z, zmin, "all", threshold, interval_count, dz = dz)
  if (is.null(out)) return(NULL)
  require_lmoments()
  if (is.null(out$Lmoments)) out$Lmoments <- metrics_Lmoments_legacy(z, zmin)
  do.call(c, unname(out))
}
