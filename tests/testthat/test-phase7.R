test_that("public validation rejects invalid scalar and interval arguments", {
  expect_error(metrics_basic(1:4, zmin = "2"), "not a number")
  expect_error(metrics_canopydensity(1:4, interval_count = 0), "not positive")
  expect_error(metrics_interval(1:4, zintervals = c(-1, 2)), "non-negative")
  expect_error(metrics_set2(1:4, rep(1L, 4), rep(1L, 4), KeepReturns = 11),
               "not all in range")
  expect_error(assert_all_are_non_negative(c(-1, 0)), "not all positive or null")
  expect_no_error(assert_all_are_non_negative(c(0, 1)))
  expect_error(assert_package_is_installed("lidRmetricsMissingDependency"),
               "is required")
  expect_no_error(assert_package_is_installed("stats"))
})

test_that("return fallbacks preserve absent and missing observations", {
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"), correct_echo2 = TRUE)
  rn <- matrix(rep(2, 4))
  nr <- c(2, 3, 2, 3)
  expect_legacy(metrics_echo(rn, nr), legacy$metrics_echo(rn, nr))
  expect_warning(out <- metrics_echo2(c(1L, 3L), zmin = 2), "threshold not applied")
  expect_identical(out, list(n_return_1 = 1L, n_return_2 = NA_integer_,
                            n_return_3 = 1L, n_return_4 = NA_integer_))
})

test_that("legacy height paths preserve constant and short samples", {
  expect_identical(metrics_canopydensity(matrix(2, 2, 2), interval_count = 3),
                   list(zpcum1 = 0, zpcum2 = 0))
  skip_if_not_installed("Lmoments")
  expect_equal(metrics_Lmoments(matrix(1:3)), metrics_Lmoments(numeric()))
})

test_that("L-moments report an unavailable optional dependency", {
  skip_if_not_installed("testthat", minimum_version = "3.2.0")
  lookup <- base::requireNamespace
  testthat::local_mocked_bindings(
    requireNamespace = function(package, ...) {
      if (identical(package, "Lmoments")) FALSE else lookup(package, ...)
    },
    .package = "base"
  )
  expect_error(metrics_Lmoments(1:4), 'Package "Lmoments" is required')
})

test_that("the KDE fallback filters heights and keeps the strongest peak", {
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  z <- matrix(c(-1, 1, 1.1, 1.2, 5.2, 5.3, 5.4))
  out <- metrics_kde(z, bw = 0.5, zmin = 0, npeaks = 1)
  expect_legacy(out, legacy$metrics_kde(z, bw = 0.5, zmin = 0, npeaks = 1))
  expect_identical(out$kde_peaks_count, 2L)
  expect_length(out, 3)
})

test_that("dense voxel fallback preserves the vertical profile", {
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  old <- data.table::getNumericRounding()
  on.exit(data.table::setNumericRounding(old))
  data.table::setNumericRounding(2L)
  x <- c(0, 0, 1, 2)
  y <- c(0, 0, 0, 1)
  z <- c(0, 1, 3, 3)
  actual <- metrics_voxels(x, y, z)
  expect_legacy(actual, legacy$metrics_voxels(x, y, z))
  expect_equal(actual$vzrumple, sqrt(3) / 3)
  expect_equal(actual$vzsd, sqrt(1 / 3))
  expect_equal(actual$vzcv, 150 * sqrt(1 / 3))
})

test_that("native computations defer numerically unsafe cases to the caller", {
  expect_null(basic_cpp(c(1e308, 1e308), NA_real_))
  expect_null(native_metric_set(c(1, 5, 2^32), NA, 2, 2^32, 2, 0:2))
  expect_identical(voxels_cpp(1:3, 1:3, 1:3, 1, NA_real_,
                              function(...) c(0, 0), voxel_histogram), FALSE)
  expect_null(rumple_indices_cpp(c(0, 1e20), c(0, 1), c(1, 2), 1))

  # Subtraction from the upper edge can round to a full grid span.
  x <- c(0.1, 1.1, 0.1, 1.1)
  y <- c(1e-16, 1e-16, 1.1, 1.1)
  z <- c(1, 2, 3, 4)
  expect_null(rumple_indices_cpp(x, y, z, 1))
  expect_null(texture_canopy_cpp(x, y, z, 1, NA_real_))
  expect_null(texture_canopy_cpp(x, y, c(1, 2, 3, Inf), 1, NA_real_))
  expect_null(texture_from_heights(c(1, Inf), 1L))
  expect_null(texture_from_heights(c(1, 1 + .Machine$double.eps), 1L))
})

# Opt in on a 64-bit host with enough free memory for an 8 GiB integer vector.
if (identical(Sys.getenv("LIDRMETRICS_TEST_LONG_VECTOR"), "true")) {
  test_that("basic counts beyond the integer limit use an R double", {
    skip_if(.Machine$sizeof.pointer < 8L, "R long vectors require a 64-bit build")
    n <- 2^31
    out <- metrics_basic(integer(n))
    expect_identical(out$n, n)
    expect_identical(out$zmax, 0L)
    expect_identical(out$zmin, 0L)
    expect_identical(out$zmean, 0)
    expect_identical(out$zvar, 0)
  })
}
