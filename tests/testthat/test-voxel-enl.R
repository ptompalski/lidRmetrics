test_that("ENL uses occupied voxel rows and leaves the default result identical", {
  x <- c(0, 0, 1, 2, 0, 1)
  y <- rep(0, length(x))
  z <- c(0, 0, 0, 0, 1, 3)
  regular <- metrics_voxels(x, y, z)
  result <- metrics_voxels(x, y, z, enl = TRUE)
  expect_identical(result, c(regular, list(ENL2 = 25 / 11)))
  expect_identical(metrics_voxels(x, y, z, enl = FALSE), regular)

  expect_identical(metrics_voxels(0:2, 0:2, 1:3, enl = TRUE)$ENL2, 3)
  expect_identical(metrics_voxels(0:2, 0:2, rep(1, 3), enl = TRUE)$ENL2, 1)
  expect_identical(metrics_voxels(0, 0, 0.5, zmin = 0, enl = TRUE)$ENL2, 1)
})

test_that("ENL layer thickness follows voxel size on native and R paths", {
  size <- 0.2
  x <- c(0, 0, 0, 0.2, 0, 0, 0.2, 0.2)
  y <- rep(0, length(x))
  z <- c(-1.01, -0.99, -0.19, -0.19, 0, 0.79, 0.99, 1.01)
  # Group independent rounded XYZ indices and count occupied cells at each height.
  indices <- sign(cbind(x, y, z)) * floor(abs(cbind(x, y, z)) / size + 0.5)
  occupied <- unique(indices, MARGIN = 1)
  mass <- as.numeric(table(occupied[, 3]))
  expect_identical(mass, c(1, 2, 1, 1, 1))
  expected <- 1 / sum((mass / sum(mass))^2)

  native <- metrics_voxels(x, y, z, size, enl = TRUE)
  expect_equal(native$ENL2, expected)
  expect_equal(metrics_voxels(x, y, z, size, zmin = 0, enl = TRUE)$ENL2, 2)

  expect_identical(metrics_voxels(c(0, 0), c(0, 0), c(0, 0.4), enl = TRUE)$ENL2, 1)
  expect_identical(metrics_voxels(c(0, 0), c(0, 0), c(0, 0.4), size, enl = TRUE)$ENL2, 2)

  rounding <- data.table::getNumericRounding()
  on.exit(data.table::setNumericRounding(rounding))
  data.table::setNumericRounding(2L)
  fallback <- metrics_voxels(x, y, z, size, enl = TRUE)
  expect_equal(fallback$ENL2, expected)
  expect_identical(fallback[names(fallback) != "ENL2"], metrics_voxels(x, y, z, size))
})

test_that("ENL returns a stable empty output and validates the opt-in flag", {
  expected_names <- names(metrics_voxels(0, 0, 1, enl = TRUE))
  empty <- metrics_voxels(numeric(), numeric(), numeric(), enl = TRUE)
  expect_identical(names(empty), expected_names)
  expect_true(all(is.na(unlist(empty))))
  expect_identical(empty$ENL2, NA_real_)
  expect_identical(metrics_voxels(0, 0, 0.49, zmin = 0, enl = TRUE), empty)
  expect_null(metrics_voxels(numeric(), numeric(), numeric()))
  for (invalid in list(1, NA, NULL, "TRUE", c(TRUE, FALSE), matrix(TRUE))) {
    expect_error(metrics_voxels(0, 0, 1, enl = invalid), "TRUE or FALSE")
  }
})

test_that("ENL is available to lidR formulas with fully filtered pixels", {
  skip_if_not_installed("terra")
  points <- list(x = c(1, 1, 11), y = c(1, 1, 1), z = c(0, 1, 0), i = 1:3,
                 ReturnNumber = rep(1L, 3), NumberOfReturns = rep(1L, 3))
  las <- suppressMessages(metric_las(points))
  result <- lidR::pixel_metrics(las, ~metrics_voxels(X, Y, Z, zmin = 0, enl = TRUE),
                                res = 10, pkg = "terra")
  expect_identical(tail(names(result), 1), "ENL2")
  expect_equal(as.vector(terra::values(result[["ENL2"]])), c(1, NA_real_))
})
