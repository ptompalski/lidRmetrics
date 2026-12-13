test_that("KDE preserves density options, peak ordering and empty results", {
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  z <- rep(c(1, 4, 8, 13), c(5, 8, 2, 9))
  for (options in list(list(), list(npeaks = 2, bw = 0.3), list(npeaks = 1L),
                       list(kernel = "rectangular", n = 129, cut = 2),
                       list(kernel = "epanechnikov", adjust = 0.4, n = 257),
                       list(weights = seq_along(z) / sum(seq_along(z)), n = 128),
                       list(zmin = 4, from = 5, to = 20),
                       list(npeaks = 2.5), list(zmin = 20))) {
    args <- c(list(z = z), options)
    expect_identical(do.call(metrics_kde, args), do.call(legacy$metrics_kde, args))
  }
  flat_top <- rep(5, 3)
  expect_identical(metrics_kde(flat_top), legacy$metrics_kde(flat_top))
  expect_identical(metrics_kde(flat_top, zmin = 5),
                   list(kde_peaks_count = NA_integer_, kde_peak1_elev = NA_real_,
                        kde_peak2_elev = NA_real_, kde_peak3_elev = NA_real_,
                        kde_peak4_elev = NA_real_, kde_peak1_value = NA_real_,
                        kde_peak2_value = NA_real_, kde_peak3_value = NA_real_,
                        kde_peak4_value = NA_real_, kde_peak1_diff = NA_real_,
                        kde_peak2_diff = NA_real_, kde_peak3_diff = NA_real_))
  expect_identical(metrics_kde(c(NA, z), na.rm = TRUE), metrics_kde(z))
  expect_error(metrics_kde(z, from = 14, to = 17, n = 3), "invalid first argument")
})

test_that("set 3 retains unrounded, rounded and unfiltered height populations", {
  skip_if_not_installed("Lmoments")
  skip_if_not_installed("geometry")
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"), correct_echo2 = TRUE)
  points <- metric_points()
  points$z[1:8] <- c(2.49, 2.5, 2.51, 3, 3 + 1e-8, 3.49, 3.5, 3.51)
  points$i[1:8] <- c(5L, 5L, 40L, 28L, 28L, 11L, 10L, 0L)
  for (zmin in c(NA, 2.5, 3, 30)) {
    for (size in c(0.5, 1)) {
      args <- c(points, list(zmin = zmin, threshold = c(5, 2, 5), dz = 0.5,
                             zintervals = c(0, 2, 3, 5), pixel_size = 0.5,
                             vox_size = size, KeepReturns = c(3, 1, 2, 3)))
      expect_legacy(do.call(metrics_set3, args), do.call(legacy$metrics_set3, args))
    }
  }
  actual <- do.call(metrics_set3, c(points, list(zmin = 3)))
  expect_identical(actual$rumple, with(points, metrics_rumple(x, y, z, 1)$rumple))
  expect_identical(actual$HOME, with(points, metrics_HOME(z, i, 3)$HOME))
  voxels <- with(points, metrics_voxels(x, y, z, 1, 3))
  expect_identical(actual[names(voxels)], voxels)
})

test_that("set 3 fallbacks and tied heights preserve the public schema", {
  skip_if_not_installed("Lmoments")
  skip_if_not_installed("geometry")
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"), correct_echo2 = TRUE)
  points <- metric_points()
  points$z <- trunc(points$z)
  points$i[] <- 0L
  for (case in list(points, within(points, i <- rep(0L, 8)),
                    within(points, i[4] <- NA_integer_),
                    within(points, i[] <- .Machine$integer.max),
                    within(points, ReturnNumber[2] <- -1L))) {
    actual <- without_warnings(do.call(metrics_set3, c(case, list(zmin = 2))))
    expected <- without_warnings(do.call(legacy$metrics_set3, c(case, list(zmin = 2))))
    expect_legacy(actual$value, expected$value)
    expect_identical(actual$warnings, expected$warnings)
  }
  expect_identical(do.call(metrics_set3, points)$HOME, max(points$z))
})

test_that("set 3 shortcuts and custom cutoffs work in lidR formulas", {
  skip_if_not_installed("Lmoments")
  skip_if_not_installed("geometry")
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"), correct_echo2 = TRUE)
  las <- suppressMessages(metric_las(metric_points()))
  old <- options(lidRmetrics.legacy = legacy)
  on.exit(options(old))
  expect_legacy(lidR::cloud_metrics(las, .metrics_set3),
                lidR::cloud_metrics(las, legacy_formula(legacy$.metrics_set3)))
  actual <- ~c(lidRmetrics::metrics_set3(X, Y, Z, Intensity, ReturnNumber,
                                       NumberOfReturns, zmin = 3, vox_size = 0.5),
               list(kde_custom = lidRmetrics::metrics_kde(Z, bw = 1, npeaks = 1)$kde_peak1_elev))
  reference <- ~c(getOption("lidRmetrics.legacy")$metrics_set3(
    X, Y, Z, Intensity, ReturnNumber, NumberOfReturns, zmin = 3, vox_size = 0.5),
    list(kde_custom = getOption("lidRmetrics.legacy")$metrics_kde(Z, bw = 1, npeaks = 1)$kde_peak1_elev))
  expect_legacy(raster_metrics(lidR::pixel_metrics(las, actual, res = 4, pkg = "terra")),
                raster_metrics(lidR::pixel_metrics(las, reference, res = 4, pkg = "terra")))
})
