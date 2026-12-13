test_that("rumple scoring preserves lidR's values and triangulation diagnostics", {
  skip_if_not_installed("geometry")
  grid <- expand.grid(x = 0:4, y = 0:3)
  x <- c(grid$x, 0.1) + 6100000
  y <- c(grid$y, 0.1) - 6100000
  z <- c(sin(grid$x) + grid$y^2, 0)
  known <- seq_len(nrow(grid))
  out <- function(f) {
    diagnostic <- capture.output(result <- without_warnings(f()), type = "message")
    list(result = result, diagnostic = diagnostic)
  }
  expected <- out(function() lidR::rumple_index(x[known], y[known], z[known]))
  actual <- out(function() metrics_rumple(x, y, z, 1)$rumple)
  expect_identical(actual, expected)

  y[] <- 0
  selected <- 16:20
  expected <- out(function() lidR::rumple_index(x[selected], y[selected], z[selected]))
  actual <- out(function() metrics_rumple(x, y, z, 1)$rumple)
  expect_identical(actual, expected)
})

test_that("rumple areas handle weighted, empty and degenerate meshes", {
  xyz <- rbind(c(0, 0, 0), c(1, 0, 0), c(0, 1, 1),
               c(3, 0, 0), c(5, 0, 0), c(3, 2, 0))
  expect_equal(rumple_area_cpp(rbind(1:3, 4:6), xyz), (sqrt(2) + 4) / 5,
               tolerance = 1e-15)
  expect_identical(rumple_area_cpp(matrix(integer(), ncol = 3L), xyz), NaN)
  tri <- rbind(1:3)
  expect_identical(rumple_area_cpp(tri, cbind(0:2, 0, 0)), NaN)
  expect_identical(rumple_area_cpp(tri, rbind(c(0, 0, 0), c(1, 0, 0), c(1, 0, 1))), Inf)
  expect_error(rumple_area_cpp(rbind(c(1L, NA_integer_, 3L)), xyz), "outside")
})

test_that("gapped canopy heights preserve interpolation ties and the buffered hull", {
  skip_if_not_installed("terra")
  if (!as.character(getNamespaceVersion("lidR")) %in% c("4.3.3", "4.3.4")) {
    skip("Canopy grid layouts verified for lidR 4.3.3 and 4.3.4")
  }
  # The regular coordinates create equal distances at the missing cell centres.
  x <- c(0, 3, 0, 2, 0, 1, 0, 0, 3)
  y <- c(0, 0, 3, 1, 2, 0, 1, 0, 3)
  z <- c(3.0005, 4, 7, 10, 6, 2.0015, -6, 3.0005, -20)
  for (size in c(0.25, 1, 2, 128)) {
    for (offset in c(-30, 6100000)) {
      coords <- list(x = offset + x * size, y = -offset + y * size)
      for (zmin in c(NA_real_, -10)) {
        keep <- is.na(zmin) | z > zmin
        data <- data.table::data.table(X = coords$x[keep], Y = coords$y[keep], Z = z[keep])
        las <- lidR::LAS(data, header = rlas::header_create(data), check = FALSE)
        expected <- lidR::rasterize_canopy(las, size, lidR::p2r(na.fill = lidR::knnidw()),
                                           pkg = "terra")
        grid <- texture_canopy_cpp(coords$x, coords$y, z, size, zmin, TRUE)
        expect_true(any(grid$heights == -Inf))
        actual <- texture_canopy_heights(grid, coords$x, coords$y, z, size, zmin)
        expect_equal(actual, terra::values(expected, mat = FALSE), tolerance = 0)
      }
    }
  }
})

test_that("native voxel histograms retain rounded endpoints and decimal grid coordinates", {
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  for (size in c(0.1, 0.3, 1)) {
    for (z in list(c(-3.5, -2.5, -2.5, -1.5, -0.5, 0.5), c(0, 0.5, 0.5, 2, 3.5, 8))) {
      args <- list(x = 6100000 + c(0, 0, 1.5, 1.5, 2, 2) * size,
                   y = -6100000 + c(0, 0, 0.5, 1, 1, 1.5) * size,
                   z = z * size, vox_size = size)
      expect_legacy(do.call(metrics_voxels, args), do.call(legacy$metrics_voxels, args))
    }
  }
  # An unusable explicit axis is returned to the original histogram for diagnostics.
  expect_error(voxels_cpp(0:4, 0:4, 0:4, 1, NA_real_, function(...) c(0, 1),
                         voxel_histogram), "not counted")
})
