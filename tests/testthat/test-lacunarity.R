test_that("lacunarity includes empty windows and distinguishes arrangements", {
  dims <- c(4, 2, 2)
  clustered <- metrics_lacunarity(c(0, 1, 1), rep(0, 3), rep(0, 3), 1, c(2, 1),
                                  dimensions = dims)
  spread <- metrics_lacunarity(c(0, 2), c(0, 0), c(0, 0), 1, c(1, 2),
                               dimensions = dims)
  # One-voxel windows include 2 occupied and 14 empty voxels in either case.
  # The two-voxel windows have masses (2, 1, 0) and (1, 1, 1), respectively.
  expect_equal(clustered, list(Lac_1vox = 8, Lac_2vox = 5 / 3))
  expect_equal(spread, list(Lac_1vox = 8, Lac_2vox = 1))

  cube <- expand.grid(x = 0:2, y = 0:2, z = 0:2)
  expect_identical(with(cube, metrics_lacunarity(x, y, z, 1, 1:4)),
                   list(Lac_1vox = 1, Lac_2vox = 1, Lac_3vox = 1, Lac_4vox = NA_real_))
})

test_that("optimized gliding windows match independent R window sums", {
  dims <- c(6L, 4L, 5L)
  origin <- c(-6, 10, -2)
  grid <- expand.grid(x = seq_len(dims[1]), y = seq_len(dims[2]), z = seq_len(dims[3]))
  for (modulus in c(2L, 3L, 7L, 13L)) {
    occupied <- with(grid, (x + y^2 + 3 * z) %% modulus == 0)
    loc <- as.matrix(grid[occupied, ])
    points <- sweep((loc - 1 + 0.5) * 0.25, 2, origin, "+")
    voxels <- array(as.integer(occupied), dims)
    reference <- vapply(1:4, function(width) {
      starts <- expand.grid(x = seq_len(dims[1] - width + 1L),
                            y = seq_len(dims[2] - width + 1L),
                            z = seq_len(dims[3] - width + 1L))
      offsets <- seq_len(width) - 1L
      mass <- vapply(seq_len(nrow(starts)), function(i) {
        sum(voxels[starts$x[i] + offsets, starts$y[i] + offsets, starts$z[i] + offsets])
      }, numeric(1))
      mean(mass^2) / mean(mass)^2
    }, numeric(1))
    result <- metrics_lacunarity(points[, 1], points[, 2], points[, 3], 0.25, 4:1,
                                 origin = origin, dimensions = dims)
    expect_equal(unname(unlist(result)), reference, tolerance = 1e-13)
  }
})

test_that("fixed and occupied bounds handle voxel faces, height limits and empty input", {
  expect_identical(metrics_lacunarity(c(-1.5, -0.5), c(0, 0), c(0, 0), 0.5, 1:2),
                   list(Lac_1vox = 1.5, Lac_2vox = NA_real_))
  expect_identical(metrics_lacunarity(c(-2.01, -2, -1.5, -1), rep(0, 4), rep(0, 4),
                                      0.5, 1, origin = c(-2, 0, 0), dimensions = c(2, 2, 2)),
                   list(Lac_1vox = 4))
  expect_identical(metrics_lacunarity(c(0, 0), c(0, 0), c(0.5, 1), 0.5, 1, zmin = 0.5,
                                      dimensions = c(2, 2, 3)), list(Lac_1vox = 12))
  missing <- list(Lac_1vox = NA_real_, Lac_2vox = NA_real_)
  expect_identical(metrics_lacunarity(numeric(), numeric(), numeric(), 1, 1:2), missing)
  expect_identical(metrics_lacunarity(0, 0, 0, 1, 1:2, zmin = 0), missing)
  expect_identical(metrics_lacunarity(0, 0, 1e300, 1, 1:2, dimensions = c(2, 2, 2)), missing)
})

test_that("lacunarity validates parameters and guards the dense grid", {
  expect_error(metrics_lacunarity(0, 0:1, 0, 1, 1), "same length")
  expect_error(metrics_lacunarity(0, Inf, 0, 1, 1), "finite numeric vectors")
  expect_error(metrics_lacunarity(0, 0, 0, 0, 1), "vox_size")
  expect_error(metrics_lacunarity(0, 0, 0, 1, c(1, 1.5)), "box_sizes")
  expect_error(metrics_lacunarity(0, 0, 0, 1, c(1, 1)), "box_sizes")
  expect_error(metrics_lacunarity(0, 0, 0, 1, 1, zmin = NaN), "zmin")
  expect_error(metrics_lacunarity(0, 0, 0, 1, 1, origin = c(0, 0)), "origin")
  expect_error(metrics_lacunarity(0, 0, 0, 1, 1, dimensions = c(2, NA, 2)), "dimensions")
  expect_error(metrics_lacunarity(0, 0, 1e300, 1, 1), "representable box indices")
  expect_error(metrics_lacunarity(0, 0, 0, 1, 2, dimensions = rep(1000, 3)), "grid is too large")
  expect_identical(metrics_lacunarity(0, 0, 0, 1, 3, dimensions = c(2, 10000, 10000)),
                   list(Lac_3vox = NA_real_))
})

test_that("lacunarity works in lidR formulas with comparable pixel domains", {
  skip_if_not_installed("terra")
  points <- list(x = c(1, 2, 11), y = rep(1, 3), z = c(1, 1, 0), i = 1:3,
                 ReturnNumber = rep(1L, 3), NumberOfReturns = rep(1L, 3))
  las <- suppressMessages(metric_las(points))
  cloud <- lidR::cloud_metrics(las, ~metrics_lacunarity(X, Y, Z, 1, 1:2))
  expect_identical(cloud, with(points, metrics_lacunarity(x, y, z, 1, 1:2)))

  metric <- ~metrics_lacunarity(X, Y, Z, 1, 1:2, zmin = 0,
                               origin = c(floor(X[1] / 10) * 10, 0, 0),
                               dimensions = c(10, 10, 2))
  pixels <- lidR::pixel_metrics(las, metric, res = 10, start = c(0, 0), pkg = "terra")
  expect_identical(names(pixels), c("Lac_1vox", "Lac_2vox"))
  expect_equal(as.vector(terra::values(pixels[["Lac_1vox"]])), c(100, NA_real_))
  # The two retained voxels appear together in two windows and alone in four.
  expect_equal(as.vector(terra::values(pixels[["Lac_2vox"]])), c(81 * 12 / 8^2, NA_real_))
})
