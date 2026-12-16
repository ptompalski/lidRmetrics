test_that("box dimension recovers line, plane and volume slopes", {
  axis <- (0:7) + 0.25
  for (dimension in 1:3) {
    points <- expand.grid(x = axis, y = if (dimension >= 2) axis else 0.25,
                         z = if (dimension == 3) axis else 0.25)
    out <- with(points, metrics_boxdim(x, y, z, box_sizes = c(4, 1, 2)))
    expect_equal(out, list(Db = as.double(dimension), Db_r2 = 1, Db_rmse = 0,
                           Db_nscales = 3L, Db_intercept = dimension * log(8)),
                 tolerance = 1e-12)
  }
})

test_that("half-open box counts and fit agree with independent R calculations", {
  points <- rbind(c(-2, 0, -1), c(-1, 0, 0), c(-1, 0, 0), c(0, 0, 0),
                  c(1 - 1e-10, 0, 0), c(1, 0, 0), c(2, 0, 0))
  expect_equal(box_counts_cpp(points[, 1], points[, 2], points[, 3], c(1, 2, 4), c(0, 0, 0)),
               c(5, 4, 3))

  offset <- c(500000.25, 6000000.25, -0.5)
  points <- sweep(points, 2, offset, `+`)
  sizes <- c(0.75, 1.25, 2.5, 4)
  local <- sweep(points, 2, offset, `-`)
  counts <- vapply(sizes, function(size) nrow(unique(floor(local / size), MARGIN = 1)), 0L)
  fit <- stats::lm(log(counts) ~ I(-log(sizes)))
  expect_equal(box_counts_cpp(points[, 1], points[, 2], points[, 3], sizes, offset), counts)
  actual <- metrics_boxdim(points[, 1], points[, 2], points[, 3], sizes, origin = offset)
  expect_equal(actual, list(Db = unname(stats::coef(fit)[2]), Db_r2 = summary(fit)$r.squared,
                            Db_rmse = sqrt(mean(stats::residuals(fit)^2)), Db_nscales = 4L,
                            Db_intercept = unname(stats::coef(fit)[1])))
  with_counts <- metrics_boxdim(points[, 1], points[, 2], points[, 3], rev(sizes),
                                origin = offset, counts = TRUE)
  count_names <- c("Nbox_0.75m", "Nbox_1.25m", "Nbox_2.5m", "Nbox_4m")
  expected_counts <- as.list(stats::setNames(as.double(counts), count_names))
  expect_identical(with_counts, c(actual, expected_counts))
})

test_that("occupied box counts match a filled grid at each default scale", {
  axis <- (0:15) + 0.25
  points <- expand.grid(x = axis, y = axis, z = axis)
  fit <- with(points, metrics_boxdim(x, y, z))
  expected <- list(Nbox_2m = 512, Nbox_4m = 64, Nbox_8m = 8, Nbox_16m = 1)
  expect_identical(with(points, metrics_boxdim(x, y, z, counts = TRUE)),
                   c(fit, expected))
  expect_identical(with(points, metrics_boxdim(x, y, z, counts = FALSE)), fit)
})

test_that("box count names retain distinct scales and ignore display options", {
  scales <- c(1, 1 + 1e-15, 2)
  old <- options(digits = 3, scipen = 100, OutDec = ",")
  on.exit(options(old))
  actual <- metrics_boxdim(0, 0, 0, scales, counts = TRUE)
  labels <- tail(names(actual), 3)
  expect_identical(labels[c(1, 3)], c("Nbox_1m", "Nbox_2m"))
  expect_identical(as.numeric(sub("^Nbox_(.*)m$", "\\1", labels)), scales)
})

test_that("box dimension applies a strict height filter and returns a stable schema", {
  empty <- list(Db = NA_real_, Db_r2 = NA_real_, Db_rmse = NA_real_, Db_nscales = 0L,
                Db_intercept = NA_real_)
  expect_identical(metrics_boxdim(numeric(), numeric(), numeric()), empty)
  expect_identical(metrics_boxdim(0:2, 0:2, 0:2, zmin = 2), empty)
  empty_counts <- c(empty, list(Nbox_2m = 0, Nbox_4m = 0, Nbox_8m = 0, Nbox_16m = 0))
  expect_identical(metrics_boxdim(numeric(), numeric(), numeric(), counts = TRUE), empty_counts)
  expect_identical(metrics_boxdim(0:2, 0:2, 0:2, zmin = 2, counts = TRUE), empty_counts)
  expect_identical(metrics_boxdim(0:2, 0:2, 0:2, zmin = 1),
                   list(Db = 0, Db_r2 = NA_real_, Db_rmse = 0, Db_nscales = 4L,
                        Db_intercept = 0))
  expect_identical(metrics_boxdim(0:32, 0:32, 0:32),
                   metrics_boxdim(0:32, 0:32, 0:32, c(2, 4, 8, 16)))
  expect_error(metrics_boxdim(0, 0:1, 0), "same length")
  expect_error(metrics_boxdim(0, Inf, 0), "finite numeric vectors")
  expect_error(metrics_boxdim(0, 0, 0, c(1, 1, 2)), "distinct")
  expect_error(metrics_boxdim(0, 0, 0, c(0, 1, 2)), "positive")
  expect_error(metrics_boxdim(0, 0, 0, c(1, 2, Inf)), "finite")
  expect_error(metrics_boxdim(0, 0, 0, c(1, 2)), "three")
  expect_error(metrics_boxdim(0, 0, 0, origin = c(0, 0)), "origin")
  expect_error(metrics_boxdim(0, 0, 0, zmin = NaN), "zmin")
  expect_error(metrics_boxdim(1e300, 0, 0), "box indices")
  for (invalid in list(1, NA, NULL, "TRUE", c(TRUE, FALSE), matrix(TRUE))) {
    expect_error(metrics_boxdim(0, 0, 0, counts = invalid), "TRUE or FALSE")
  }
})

test_that("box dimension works in cloud and raster formulas", {
  skip_if_not_installed("terra")
  points <- metric_points()
  las <- suppressMessages(metric_las(points))
  expected <- with(points, metrics_boxdim(x, y, z))
  expect_equal(lidR::cloud_metrics(las, .metrics_boxdim), expected)
  by_pixel <- lidR::pixel_metrics(las, .metrics_boxdim, res = 10, pkg = "terra")
  expect_identical(names(by_pixel), names(expected))
  explicit <- lidR::pixel_metrics(las, ~metrics_boxdim(X, Y, Z, c(1, 2, 4)), res = 10,
                                  pkg = "terra")
  expect_true(all(terra::values(explicit[["Db_nscales"]], na.rm = TRUE) == 3))
})

test_that("box count layers work when a pixel has no points above the cutoff", {
  skip_if_not_installed("terra")
  points <- list(x = c(1, 1, 2, 11), y = rep(1, 4), z = c(0, 1, 1, 0),
                 i = 1:4, ReturnNumber = rep(1L, 4), NumberOfReturns = rep(1L, 4))
  las <- suppressMessages(metric_las(points))
  metric <- ~metrics_boxdim(X, Y, Z, box_sizes = c(4, 1, 2), zmin = 0, counts = TRUE)
  expected <- with(points, metrics_boxdim(x, y, z, c(4, 1, 2), zmin = 0, counts = TRUE))
  expect_identical(lidR::cloud_metrics(las, metric), expected)
  by_pixel <- lidR::pixel_metrics(las, metric, res = 10, pkg = "terra")
  expect_identical(names(by_pixel), names(expected))
  expect_identical(as.vector(terra::values(by_pixel[["Nbox_1m"]])), c(2, 0))
  expect_identical(as.vector(terra::values(by_pixel[["Nbox_4m"]])), c(1, 0))
  expect_true(is.na(terra::values(by_pixel[["Db"]])[2]))
})
