test_that("echo2 counts actual return numbers when categories are missing", {
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  returns <- c(1L, 3L, 3L)
  expect_identical(legacy$metrics_echo2(returns), list(
    n_return_1 = 1L, n_return_2 = 2L, n_return_3 = NA_integer_, n_return_4 = NA_integer_
  ))
  expected <- list(
    n_return_1 = 1L, n_return_2 = NA_integer_, n_return_3 = 2L, n_return_4 = NA_integer_
  )
  expect_identical(metrics_echo2(returns), expected)
  expect_identical(metrics_echo2(as.double(returns)), expected)
  expect_identical(metrics_echo2(c(1L, 2L, 3L, 3L), z = c(3, 2, 4, 5), zmin = 2), expected)
  expect_identical(metrics_echo2(c(returns, NA_integer_), c(3, 2, 2, 1)), list(
    n_return_1 = 1L, n_return_2 = NA_integer_, n_return_2 = NA_integer_, n_return_3 = 2L
  ))
  expect_identical(metrics_echo2(returns, NULL), list(n_return_1 = 1L, n_return_3 = 2L))
  expect_identical(metrics_echo2(integer()), lapply(expected, function(x) NA_integer_))
  expect_error(metrics_echo2(integer(), NULL))
  expect_error(metrics_echo2(returns, numeric()))
})

test_that("echo2 preserves actual labels on the native and R paths", {
  expect_identical(metrics_echo2(c(0L, 2L, 2L), NULL), list(n_return_0 = 1L, n_return_2 = 2L))
  expect_identical(metrics_echo2(c(0L, 1L, 3L, 3L), 1:3), list(
    n_return_1 = 1L, n_return_2 = NA_integer_, n_return_3 = 2L
  ))
  expect_identical(metrics_echo2(c(-3L, 1L, 3L, 3L, 16L), 1:3), list(
    n_return_1 = 1L, n_return_2 = NA_integer_, n_return_3 = 2L
  ))
  expect_identical(metrics_echo2(c(-3, 1, 16, Inf, NA), NULL), list(
    `n_return_-3` = 1L, n_return_1 = 1L, n_return_16 = 1L, n_return_Inf = 1L
  ))
  expect_identical(metrics_echo2(c(1, 1 + 1e-15, 2), 1:2), list(n_return_1 = 1L, n_return_2 = 1L))
  returns <- factor(c(3, 1), levels = c(10, 3, 1))
  expect_identical(metrics_echo2(returns, NULL), list(n_return_10 = 0L, n_return_3 = 1L, n_return_1 = 1L))
  expect_identical(metrics_echo2(returns, c(10, 3, 2)), list(
    n_return_2 = NA_integer_, n_return_3 = 1L, n_return_10 = 0L
  ))
})

test_that("lidR shortcuts and metric sets retain third returns in the third band", {
  points <- metric_points()
  points$ReturnNumber[points$ReturnNumber == 2L] <- 3L
  points$NumberOfReturns <- pmax(points$NumberOfReturns, points$ReturnNumber)
  las <- suppressMessages(metric_las(points))
  expected <- list(n_return_1 = 40L, n_return_2 = NA_integer_, n_return_3 = 24L, n_return_4 = NA_integer_)
  expect_identical(lidR::cloud_metrics(las, .metrics_echo2), expected)
  raster <- lidR::pixel_metrics(las, .metrics_echo2, res = 8, pkg = "terra")
  expect_identical(names(raster), names(expected))
  expect_true(all(is.na(terra::values(raster[["n_return_2"]]))))
  expect_equal(sum(terra::values(raster[["n_return_3"]]), na.rm = TRUE), 24)

  skip_if_not_installed("Lmoments")
  expect_identical(lidR::cloud_metrics(las, .metrics_set2)[names(expected)], expected)
  skip_if_not_installed("geometry")
  attached <- "package:lidR" %in% search()
  if (!attached) suppressWarnings(suppressPackageStartupMessages(library(lidR)))
  on.exit(if (!attached) detach("package:lidR"), add = TRUE)
  expect_identical(lidR::cloud_metrics(las, .metrics_set3)[names(expected)], expected)
})
