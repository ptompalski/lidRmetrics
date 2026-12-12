rumple_reference <- function() {
  legacy_metrics(test_path("fixtures", "legacy", "R"), correct_echo2 = TRUE)
}

rumple_reference_indices <- function(x, y, z, pixel_size) {
  data <- data.table::data.table(X = x, Y = y, Z = z, index = seq_along(z))
  las <- lidR::LAS(data, header = rlas::header_create(data), check = FALSE)
  lidR::decimate_points(las, lidR::highest(pixel_size))$index
}

test_that("rumple decimation keeps the first maximum and the original point order", {
  skip_if_not_installed("lidR", "4.3.3")
  eps <- 1e-8
  x <- c(3, 0, 0.1, 0, 0, 3, 0, 0, 1 - eps, 1, 2, -0.5)
  y <- c(0, 0.1, 0.1, 1 - eps, 1 + eps, 0, 1, 1, -1, -1, -1, -0.5)
  z <- c(-8, -3, -3, -4, 4, -7, 3, 3, 1, 5, 6, 0)
  expected <- c(5L, 6L, 7L, 9L, 10L, 11L, 12L)
  expect_identical(rumple_reference_indices(x, y, z, 1), expected)
  expect_identical(rumple_indices_cpp(x, y, z, 1), expected)

  # A rightmost or bottommost point exactly on the outer edge belongs to the grid.
  x <- c(-4, -3.5, -3, -2.5, -1.5, -1)
  y <- c(3.5, 2.5, 2.5, 1.5, 1, 1)
  z <- c(0, 2, 2, 3, 4, 5)
  expect_identical(rumple_indices_cpp(x, y, z, 1), rumple_reference_indices(x, y, z, 1))
})

test_that("rumple selects the same original points on decimal grids and across gaps", {
  skip_if_not_installed("lidR", "4.3.3")
  set.seed(8104)
  for (pixel_size in c(0.1, 0.3, 1.25)) {
    for (offset in c(0, -10, 6100000)) {
      x <- offset + sample(-5:5, 200, TRUE) * pixel_size / 2
      y <- -offset + sample(-5:5, 200, TRUE) * pixel_size / 2
      z <- as.double(sample(-2:5, 200, TRUE))
      expect_identical(rumple_indices_cpp(x, y, z, pixel_size),
                       rumple_reference_indices(x, y, z, pixel_size))
    }
  }
  x <- c(-400, 0, 0.1, 300, 500)
  y <- c(500, 0.2, 0.1, 500, -400)
  z <- c(4, 3, 3, -2, 0)
  expect_identical(rumple_indices_cpp(x, y, z, 1), c(1L, 2L, 4L, 5L))
  expect_identical(rumple_indices_cpp(x, y, z, 1), rumple_reference_indices(x, y, z, 1))
})

test_that("standalone rumple preserves the score, cutoff, and result schema", {
  skip_if_not_installed("geometry")
  legacy <- rumple_reference()$metrics_rumple
  # Every retained point lies on the plane z = x + 2*y.
  x <- c(0, 3.1, 0.2, 2, 1.8, 4)
  y <- c(0, 0.2, 3, 4.1, 1.7, 1.8)
  z <- x + 2 * y
  expected <- list(rumple = sqrt(6))
  expect_equal(legacy(x, y, z, 1), expected, tolerance = 1e-13)
  expect_equal(metrics_rumple(x, y, z, 1), expected, tolerance = 1e-13)

  x <- c(x, 3.1, 3.2, NA_real_)
  y <- c(y, 0.2, 0.3, NA_real_)
  z <- c(z, z[2], z[2], -1)
  for (pixel_size in c(0.3, 1, 1.25)) {
    for (zmin in c(-1, 0, z[2], max(z), Inf)) {
      expect_identical(without_warnings(metrics_rumple(x, y, z, pixel_size, zmin)),
                       without_warnings(legacy(x, y, z, pixel_size, zmin)))
    }
  }
  expect_identical(metrics_rumple(x[1:2], y[1:2], z[1:2], 1), list(rumple = NA_real_))
  expect_identical(metrics_rumple(x[1:3], y[1:3], z[1:3], 1), list(rumple = NA_real_))
  expect_identical(metrics_rumple(x[1:6], y[1:6], z[1:6], 100), list(rumple = NA_real_))
})

test_that("rumple preserves scoring diagnostics and fallback behavior", {
  skip_if_not_installed("geometry")
  legacy <- rumple_reference()$metrics_rumple
  z <- c(1, 3, 4, 2, 5)
  x <- c(0, 1, 2, 3, 4)
  y <- c(0, 2, 1, 2, 1)
  expect_message(result <- metrics_rumple(x, rep(0, 5), z, 1), "rumple_index.*returned NA")
  expect_identical(result, list(rumple = NA_real_))

  for (points in list(list(x = c(0, 1, 1, 0), y = c(0, 0, 1, 1), z = z[1:4]),
                      list(x = x, y = y, z = replace(z, 1, Inf)),
                      list(x = x[1:2], y = y[-5], z = z[-5]))) {
    args <- c(points, list(pixel_size = 1))
    expect_identical(suppressMessages(without_warnings(do.call(metrics_rumple, args))),
                     suppressMessages(without_warnings(do.call(legacy, args))))
  }
  expect_error(metrics_rumple(as.integer(x), y, z, 1), "X is not of type double")
  expect_error(metrics_rumple(x, y, z, 0), "not all positive")
  expect_error(metrics_rumple(x, y, z, c(1, 2)))
  expect_error(metrics_rumple(x, y, replace(z, 1, NA_real_), 1))
})

test_that("rumple works in cloud and raster formulas with its legacy set 3 cutoff", {
  skip_if_not_installed("geometry")
  skip_if_not_installed("terra")
  skip_if_not_installed("Lmoments")
  legacy <- rumple_reference()
  old <- options(lidRmetrics.legacy = legacy)
  on.exit(options(old), add = TRUE)
  points <- metric_points()
  las <- suppressMessages(metric_las(points))

  cloud <- lidR::cloud_metrics(las, .metrics_rumple)
  expected <- lidR::cloud_metrics(las, legacy_formula(legacy$.metrics_rumple))
  expect_identical(cloud, expected)
  pixel <- lidR::pixel_metrics(las, .metrics_rumple, res = 10, pkg = "terra")
  expected <- lidR::pixel_metrics(las, legacy_formula(legacy$.metrics_rumple),
                                  res = 10, pkg = "terra")
  expect_identical(raster_metrics(pixel), raster_metrics(expected))

  set3 <- do.call(metrics_set3, c(points, list(zmin = 12, pixel_size = 0.5)))
  expect_identical(set3$rumple, with(points, legacy$metrics_rumple(x, y, z, 0.5)$rumple))
  expect_false(isTRUE(all.equal(set3$rumple,
                               with(points, metrics_rumple(x, y, z, 0.5, 12)$rumple))))
})
