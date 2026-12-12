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
  probabilities <- if (family == "percentiles") height_probabilities else numeric()
  if (length(threshold)) {
    threshold <- named_height_thresholds(threshold)
  }
  height_statistics_cpp(z, if (is.na(zmin)) NA_real_ else zmin, family,
                        probabilities, threshold, interval_count, dz,
                        if (is.na(zmax)) NA_real_ else zmax, seq)
}

named_height_thresholds <- function(threshold) {
  stats::setNames(as.double(threshold), paste0("pzabove", threshold))
}
