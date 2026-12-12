test_that("basic keeps its schema, strict filter and moment conventions", {
  expect_identical(names(metrics_basic(numeric())), c(
    "n", "zmax", "zmin", "zmean", "zvar", "zsd", "zcv", "zskew", "zkurt"
  ))
  expect_identical(metrics_basic(c(-1, 0), zmin = 0), metrics_basic(numeric()))
  expect_identical(metrics_basic(numeric())$n, NA_integer_)
  expect_equal(metrics_basic(c(-1, 0, 2, 4, 6), zmin = 0), list(
    n = 3L, zmax = 6, zmin = 2, zmean = 4, zvar = 4, zsd = 2, zcv = 50,
    zskew = 0, zkurt = 1.5
  ))
  expect_identical(metrics_basic(5)$zvar, NA_real_)
  expect_identical(metrics_basic(rep(5, 3))$zskew, NaN)
  expect_identical(metrics_basic(c(1, NA_real_))$zmean, NA_real_)
  expect_identical(metrics_basic(c(-1, 1))$zcv, Inf)
  expect_error(metrics_basic(1, zmin = numeric()))
})

test_that("percentiles, threshold proportions and intervals have distinct boundaries", {
  quantiles <- metrics_percentiles(c(0, 10))
  expect_identical(names(quantiles), paste0("zq", c(1, seq(5, 95, 5), 99)))
  expect_equal(quantiles$zq1, 0.1)
  expect_equal(quantiles$zq25, 2.5)
  expect_equal(quantiles$zq99, 9.9)
  expect_error(metrics_percentiles(c(1, NaN)))
  expect_identical(metrics_percabove(c(-1, 2, 5, 6), zmin = 2),
                   list(pzabovemean = 50, pzabove2 = 100, pzabove5 = 50))
  expect_identical(metrics_percabove(0, zmin = 0),
                   list(pzabovemean = NaN, pzabove2 = NaN, pzabove5 = NaN))
  expect_error(metrics_percabove(1, threshold = 0))

  interval <- getFromNamespace("metrics_interval", "lidRmetrics")
  counts <- function(right) {
    out <- suppressWarnings(interval(c(-1, -1e-8, 0, 1 - 1e-8, 1, 1 + 1e-8, 2),
                                     c(0, 1), right = right))
    expect_identical(names(out), c("pz_below_0", "pz_0-1", "pz_above_1"))
    unname(unlist(out))
  }
  expect_equal(counts(FALSE), c(1, 2, 4) / 7 * 100)
  expect_equal(counts(TRUE), c(3, 3, 1) / 7 * 100)
  expect_identical(interval(c(-1, 0), 0, zmin = 0),
                   list(pz_below_0 = 0, pz_above_0 = 0))
  expect_error(interval(1, c(0, 0)), "strictly increasing")
  expect_error(interval(1, 0, zmin = Inf))
})

test_that("return metrics keep their denominators and missing-category conventions", {
  one <- c(1L, 1L, 2L, 3L, 0L, 3L)
  total <- c(1L, 3L, 3L, 3L, 1L, 2L)
  expect_identical(metrics_echo(one, total), list(
    n_first = 2L, n_intermediate = 1L, n_last = 1L, n_single = 1L, n_multiple = 3L,
    p_first = 50, p_intermidiate = 25, p_last = 25, p_single = 25, p_multiple = 75,
    ratio_last_first = 0.5, ratio_intermediate_first = 0.5, ratio_multiple_single = 3
  ))
  expect_identical(metrics_echo(0L, 1L)$p_first, NaN)
  expect_identical(metrics_echo(integer(), integer())$p_first, NA_real_)
  expect_error(metrics_echo(c(NA_integer_, 1L), c(1L, 1L)))
  expect_warning(metrics_echo(one, total, zmin = 2), "threshold not applied")
  expect_identical(metrics_echo2(one[one > 0L], KeepReturns = c(4, 3, 1)),
                   list(n_return_1 = 2L, n_return_3 = 2L, n_return_4 = NA_integer_))
  # Legacy echo2 uses factor level positions when the observed returns have gaps.
  expect_identical(metrics_echo2(c(1L, 3L, 3L)),
                   list(n_return_1 = 1L, n_return_2 = 2L, n_return_3 = NA_integer_,
                        n_return_4 = NA_integer_))
  expect_identical(metrics_echo2(c(0L, 2L, 2L), KeepReturns = NULL),
                   list(n_return_1 = 1L, n_return_2 = 2L))
  expect_identical(metrics_echo2(one, z = c(0, 2, 3, 4, 0, 0), zmin = 2),
                   list(n_return_1 = 1L, n_return_2 = 1L, n_return_3 = NA_integer_,
                        n_return_4 = NA_integer_))
})

test_that("HOME keeps inclusive sums, ties and empty output", {
  expect_identical(metrics_HOME(c(1, 2, 3), c(2, 1, 2)), list(HOME = 2))
  expect_identical(metrics_HOME(c(1, 2, 9), c(0, 0, 0)), list(HOME = 9))
  expect_identical(metrics_HOME(c(1, 1, 2), c(3, 1, 1)), list(HOME = 1))
  expect_identical(metrics_HOME(c(1, 2), c(5, 10), zmin = 2), list(HOME = numeric()))
  expect_error(metrics_HOME(1:3, 1:2))
})

test_that("voxels use grid occupancy and filter rounded heights", {
  out <- metrics_voxels(c(0, 2, 2, 2), rep(0, 4), c(1, 1, 3, 3))
  expect_identical(out$vn, 3L)
  expect_equal(out$vFRall, 100 / 3)
  expect_equal(out$vFRcanopy, 75)
  expect_equal(out[c("OpenGapSpace", "ClosedGapSpace", "Euphotic", "Oligophotic")],
               as.list(c(OpenGapSpace = 100 / 3, ClosedGapSpace = 100 / 6,
                         Euphotic = 100 / 3, Oligophotic = 100 / 6)))
  expect_identical(metrics_voxels(c(0.5, 1.5), c(0.5, 1.5), c(0.5, 1.5),
                                  zmin = 1.75)$vn, 1L)
  expect_identical(metrics_voxels(0, 0, 0.5, zmin = 0)$vn, 1L)
  expect_null(metrics_voxels(0, 0, 0.49, zmin = 0))
  expect_null(metrics_voxels(numeric(), numeric(), numeric()))
})
