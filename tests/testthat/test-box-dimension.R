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
})

test_that("box dimension applies a strict height filter and returns a stable schema", {
  empty <- list(Db = NA_real_, Db_r2 = NA_real_, Db_rmse = NA_real_, Db_nscales = 0L,
                Db_intercept = NA_real_)
  expect_identical(metrics_boxdim(numeric(), numeric(), numeric()), empty)
  expect_identical(metrics_boxdim(0:2, 0:2, 0:2, zmin = 2), empty)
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
