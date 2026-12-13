test_that("core height metrics preserve threshold, bin and moment definitions", {
  expect_equal(metrics_percentiles(c(-1, 0, 2, 4, 6), zmin = 0)$zq25, 3)
  expect_identical(metrics_percabove(c(0, 2, 4, 6), threshold = c(4, 2, 4)),
                   list(pzabovemean = 50, pzabove4 = 25, pzabove2 = 50, pzabove4 = 25))
  # The minimum is excluded and the maximum falls in an index past the table.
  expect_equal(metrics_canopydensity(0:4, 4),
               list(zpcum1 = 0, zpcum2 = 100 / 3, zpcum3 = 100 / 3 * 2))
  expect_identical(metrics_canopydensity(c(0, 1, 4), 4)$zpcum3, 100)
  dispersion <- metrics_dispersion(c(-5L, -3L, -1L))
  expect_identical(dispersion$ziqr, 2)
  expect_equal(dispersion$zMADmean, 4 / 3)
  expect_identical(dispersion$zMADmedian, 2L)
  expect_identical(dispersion$CRR, 0.5)
  expect_identical(dispersion$zentropy, NA_real_)

  skip_if_not_installed("Lmoments")
  expect_equal(metrics_Lmoments(1:4), list(
    L1 = 2.5, L2 = 5 / 6, L3 = 0, L4 = 0, Lskew = 0, Lkurt = 0, Lcoefvar = 1 / 3
  ))
  expect_identical(metrics_Lmoments(1:3), metrics_Lmoments(numeric()))
})

test_that("core wrappers agree with the reference on ties, types and legacy cases", {
  skip_if_not_installed("Lmoments")
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  attached <- "package:lidR" %in% search()
  if (!attached) suppressWarnings(suppressPackageStartupMessages(library(lidR)))
  on.exit(if (!attached) detach("package:lidR"), add = TRUE)

  inputs <- list(integer(), numeric(), 2L, c(2L, 4L), 1:101,
                 c(-6, -3, 0, 3, 6), c(0, 0, 0.1, 0.3, 0.4, 0.4),
                 c(0, 1), c(0, 5, 20), rep(5, 9), c(a = 1, b = 2, c = 3),
                 c(1e12, 1e12 + 0.01, 1e12 + 0.02, 1e12 + 0.02),
                 c(1e16, 0, 0, 1, -1e16), c(-1e-300, 1e-300, 2e-300, 3e-300),
                 c(0L, 1L, .Machine$integer.max), matrix(1:6, ncol = 1))
  for (z in inputs) {
    for (zmin in c(NA, -0.5, 0.3, 1e17)) {
      expect_legacy(metrics_percentiles(z, zmin), legacy$metrics_percentiles(z, zmin))
      expect_legacy(metrics_percabove(z, c(2.1, 1, 2.1), zmin),
                    legacy$metrics_percabove(z, c(2.1, 1, 2.1), zmin))
      expect_legacy(metrics_canopydensity(z, 7, zmin), legacy$metrics_canopydensity(z, 7, zmin))
      expect_legacy(metrics_Lmoments(z, zmin), legacy$metrics_Lmoments(z, zmin))
      # Keep legacy entropy bins bounded for heights far outside plot scales.
      if (!length(z) || max(z) < 1000) {
        expect_legacy(metrics_dispersion(z, .3, zmin, 4.5),
                      legacy$metrics_dispersion(z, .3, zmin, 4.5))
      }
    }
  }
  z <- as.integer(c(-.Machine$integer.max, -1, 0))
  expect_legacy(metrics_dispersion(z), legacy$metrics_dispersion(z))
  z <- as.integer(c(-.Machine$integer.max, -.Machine$integer.max + 1, 0))
  expect_legacy(metrics_dispersion(z), legacy$metrics_dispersion(z))
  z <- as.integer(c(-.Machine$integer.max, 0, 1))
  expect_legacy(metrics_dispersion(z), legacy$metrics_dispersion(z))
  expect_error(metrics_percabove(1:4, numeric()), "names")
  expect_legacy(metrics_percabove(c(0, 2, NA, Inf), c(2, Inf), zmin = -Inf),
                legacy$metrics_percabove(c(0, 2, NA, Inf), c(2, Inf), zmin = -Inf))
  expect_legacy(metrics_canopydensity(1:4, 2.5), legacy$metrics_canopydensity(1:4, 2.5))
  # Older Lmoments versions can error on NA. Preserve the upstream outcome.
  lmoments_outcome <- function(expr) {
    without_warnings(tryCatch(expr, error = function(error) {
      list(class = class(error), message = conditionMessage(error))
    }))
  }
  z <- c(1, 2, 3, NA_real_)
  expect_identical(lmoments_outcome(metrics_Lmoments(z)),
                   lmoments_outcome(legacy$metrics_Lmoments(z)))
  expect_error(metrics_percentiles(c(1, Inf, NA_real_)), "missing values")
  expect_error(metrics_canopydensity(1:4, 1), "names")
  expect_error(suppressWarnings(metrics_canopydensity(c(-1L, .Machine$integer.max))),
               "invalid")
})

test_that("the shared set 1 height context matches standalone calls and the pinned set", {
  skip_if_not_installed("Lmoments")
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  attached <- "package:lidR" %in% search()
  if (!attached) suppressWarnings(suppressPackageStartupMessages(library(lidR)))
  on.exit(if (!attached) detach("package:lidR"), add = TRUE)

  for (z in list(numeric(), c(0, 2), rep(2, 9), -4:5, metric_points()$z)) {
    for (cutoff in c(NA, -1, 2)) {
      thresholds <- c(4, 1, 4)
      expect_legacy(
        metrics_set1(z, cutoff, threshold = thresholds, dz = 0.5, interval_count = 7),
        legacy$metrics_set1(z, cutoff, threshold = thresholds, dz = 0.5, interval_count = 7)
      )
      standalone <- c(metrics_basic(z, cutoff), metrics_percentiles(z, cutoff),
                      metrics_percabove(z, thresholds, cutoff), metrics_dispersion(z, 0.5, cutoff),
                      metrics_canopydensity(z, 7, cutoff), metrics_Lmoments(z, cutoff))
      shared <- metrics_set1(z, cutoff, threshold = thresholds, dz = 0.5, interval_count = 7)
      expect_identical(shared[seq_along(standalone)], standalone)
    }
  }
  expect_legacy(metrics_set1(1:8, threshold = Inf, interval_count = 2.5),
                legacy$metrics_set1(1:8, threshold = Inf, interval_count = 2.5))
})
