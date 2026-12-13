height_probabilities <- c(0.01, seq(0.05, 0.95, 0.05), 0.99)
names(height_probabilities) <- paste0("zq", height_probabilities * 100)

# Recognize one finite numeric scalar without matrix or class attributes.
height_scalar <- function(x) {
  is.vector(x, "numeric") && length(x) == 1L && is.finite(x)
}

# Check vector shape and cutoff for native height dispatch.
# C++ checks individual heights.
native_heights <- function(z, zmin) {
  is.vector(z, "numeric") && is.vector(zmin) && length(zmin) == 1L &&
    (is.na(zmin) || height_scalar(zmin))
}

# Recognize non-empty vectors of finite, positive thresholds in metres.
native_height_thresholds <- function(threshold) {
  is.vector(threshold, "numeric") && length(threshold) > 0L &&
    all(is.finite(threshold) & threshold > 0)
}

# Check that the interval count fits the C++ counter type and gives an interior break.
native_height_intervals <- function(interval_count) {
  height_scalar(interval_count) && interval_count >= 2 &&
    interval_count <= .Machine$integer.max && interval_count == floor(interval_count)
}

# Prepare names, default cutoffs and R sequence rounding for a single height kernel.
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

# Translate threshold values to named doubles in the order requested.
named_height_thresholds <- function(threshold) {
  stats::setNames(as.double(threshold), paste0("pzabove", threshold))
}
