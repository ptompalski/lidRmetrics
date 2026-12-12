test_that("return counts preserve filters, missing categories and output types", {
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  returns <- c(0L, 1L, 3L, 3L, 4L, 2L, 1L)
  totals <- c(1L, 1L, 3L, 4L, 3L, 2L, 2L)
  z <- c(9, 2, 3, 3.5, 4, 5, 6)
  expect_identical(metrics_echo(returns, totals, z, 2), list(
    n_first = 1L, n_intermediate = 1L, n_last = 2L, n_single = 0L, n_multiple = 4L,
    p_first = 25, p_intermidiate = 25, p_last = 50, p_single = 0, p_multiple = 100,
    ratio_last_first = 2, ratio_intermediate_first = 1, ratio_multiple_single = NA_real_
  ))
  expect_identical(metrics_echo2(c(1, 3, 3, NA), c(3, 2, 2, 1)), list(
    n_return_1 = 1L, n_return_2 = 2L, n_return_2 = 2L, n_return_3 = NA_integer_
  ))
  for (cutoff in c(NA, 2, 9)) {
    expect_legacy(metrics_echo(returns, totals, z, cutoff),
                  legacy$metrics_echo(returns, totals, z, cutoff))
    for (keep in list(NULL, numeric(), c(10, 3, 2, 2, 1), c(2, 1.5))) {
      if ((!is.null(keep) && !length(keep)) || (is.null(keep) && identical(cutoff, 9))) {
        expect_error(metrics_echo2(returns, keep, z, cutoff), "replacement has 1 row")
        next
      }
      expect_legacy(metrics_echo2(returns, keep, z, cutoff),
                    legacy$metrics_echo2(returns, keep, z, cutoff))
    }
  }
  expect_legacy(metrics_echo(1:4, c(2, 3)), legacy$metrics_echo(1:4, c(2, 3)))
  expect_legacy(metrics_echo(c(Inf, 1), c(Inf, 1)), legacy$metrics_echo(c(Inf, 1), c(Inf, 1)))
  expect_error(metrics_echo(c(1, NA), c(1, 2)), "missing value")
  expect_legacy(metrics_echo2(factor(c(3, 1), levels = c(4, 3, 1)), NULL),
                legacy$metrics_echo2(factor(c(3, 1), levels = c(4, 3, 1)), NULL))
  expect_legacy(metrics_echo2(c(-3, 16, Inf, NA, 1 + 1e-15), NULL),
                legacy$metrics_echo2(c(-3, 16, Inf, NA, 1 + 1e-15), NULL))
})

test_that("interval percentages retain histogram fuzz and the full denominator", {
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  z <- c(-1, -1e-8, 0, 1 - 1e-8, 1, 1 + 1e-8, 2, NA, Inf, -Inf)
  expect_identical(metrics_interval(z, c(0, 1)),
                   list(pz_below_0 = 10, `pz_0-1` = 20, pz_above_1 = 40))
  expect_identical(metrics_interval(z, c(0, 1), right = TRUE),
                   list(pz_below_0 = 30, `pz_0-1` = 30, pz_above_1 = 10))
  for (breaks in list(0, c(0, 1), c(0, 0.15, 1), c(0, 0.15, 1, 2, 5),
                      c(0, 1e-12, 1, 2, 5, 10))) {
    for (right in c(FALSE, TRUE)) {
      for (heights in list(z, head(z, 7), 0:4, numeric(), c(NA, Inf))) {
        for (cutoff in c(NA, 0, 5)) {
          expect_legacy(metrics_interval(heights, breaks, cutoff, right),
                        legacy$metrics_interval(heights, breaks, cutoff, right))
        }
      }
    }
  }
})

test_that("LAD uses cumulative right-closed counts and keeps empty-layer conventions", {
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  expected <- 2 * log(c(2, 3 / 2, 4 / 3))
  expect_equal(metrics_lad(c(0, 3, 4, 5)), list(
    lad_min = min(expected), lad_max = max(expected), lad_mean = mean(expected),
    lad_cv = stats::sd(expected) / mean(expected), lad_sum = sum(expected)
  ))
  expect_identical(metrics_lad(c(0, 2, 2)), list(
    lad_min = NA_real_, lad_max = NA_real_, lad_mean = NaN, lad_cv = NA_real_, lad_sum = 0
  ))
  for (z in list(c(-2, 0, 1, 2, 4, 8), 4:8, rep(3, 3), c(3, 3, 6),
                 c(0, 3 - 1e-8, 3, 3 + 1e-8, 6), c(0, 1), numeric())) {
    for (dz in c(0.15, 1, 2.25)) {
      for (cutoff in c(NA, 2, 10)) {
        for (z0 in c(-1, 2, 4)) {
          expect_legacy(metrics_lad(z, cutoff, dz, k = 0.7, z0 = z0),
                        legacy$metrics_lad(z, cutoff, dz, k = 0.7, z0 = z0))
        }
      }
    }
  }
  expect_legacy(metrics_lad(c(0, 3:5), k = 0), legacy$metrics_lad(c(0, 3:5), k = 0))
  expect_legacy(metrics_lad(c(0L, 4L, 8L), dz = 2L, k = 2L, z0 = 1L),
                legacy$metrics_lad(c(0L, 4L, 8L), dz = 2L, k = 2L, z0 = 1L))
  expect_error(metrics_lad(c(0, 1, NA)))
})

test_that("return and vertical shortcuts work in a custom lidR formula", {
  las <- suppressMessages(metric_las(metric_points()))
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  expect_legacy(
    lidR::cloud_metrics(las, ~c(
      lidRmetrics::metrics_dispersion(Z, zmax = 12),
      lidRmetrics::metrics_lad(Z), lidRmetrics::metrics_interval(Z),
      lidRmetrics::metrics_echo(ReturnNumber, NumberOfReturns),
      lidRmetrics::metrics_echo2(ReturnNumber)
    )),
    c(legacy$metrics_dispersion(las$Z, zmax = 12),
      legacy$metrics_lad(las$Z), legacy$metrics_interval(las$Z),
      legacy$metrics_echo(las$ReturnNumber, las$NumberOfReturns),
      legacy$metrics_echo2(las$ReturnNumber))
  )
  old <- options(lidRmetrics.legacy = legacy)
  on.exit(options(old))
  for (metric in c("lad", "interval", "echo", "echo2", "dispersion")) {
    shortcut <- paste0(".metrics_", metric)
    expect_legacy(
      lidR::cloud_metrics(las, getExportedValue("lidRmetrics", shortcut)),
      lidR::cloud_metrics(las, legacy_formula(legacy[[shortcut]]))
    )
  }
})

test_that("entropy and VCI use positive heights, distinct maxima and open top bins", {
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  z <- c(-5, 0, 0.5, 1, 2, 3, 4)
  result <- metrics_dispersion(z, dz = 1, zmax = 3)
  expect_equal(result$zentropy, log(4) / log(4))
  expect_equal(result$VCI, 1)
  expect_identical(metrics_dispersion(c(0, 3, 3))$zentropy, NA_real_)
  expect_identical(metrics_dispersion(c(0, 0.5))$zentropy, NA_real_)
  expect_warning(metrics_dispersion(4:8, zmax = 3), "no non-missing arguments")
  expect_error(metrics_dispersion(c(0, 3, Inf)))
  for (z in list(z, c(-1, 0), 2:8, c(2, 2 + 1e-12, 2.5, 3), numeric())) {
    for (dz in c(0.2, 1, 1.25)) {
      for (zmax in c(NA, 2, 3.01, 8)) {
        for (cutoff in c(NA, 2)) {
          expect_legacy(metrics_dispersion(z, dz, cutoff, zmax),
                        legacy$metrics_dispersion(z, dz, cutoff, zmax))
        }
      }
    }
  }
})
