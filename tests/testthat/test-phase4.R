test_that("integrated sets retain each component's boundaries and return population", {
  skip_if_not_installed("Lmoments")
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"), correct_echo2 = TRUE)
  z <- c(-1, 0, 2, 2 + 1e-8, 3 - 1e-8, 3, 3 + 1e-8, 4, 5, 6, 7)
  rn <- c(1L, 1L, 2L, 0L, 1L, 3L, 3L, 4L, 3L, 1L, 1L)
  nr <- c(1L, 1L, 2L, 1L, 1L, 2L, 3L, 3L, 3L, 2L, 1L)
  threshold <- c(5, 2, 5)
  breaks <- c(0, 2, 3, 5)
  set1 <- metrics_set1(z, 2, threshold, 0.5, 7, breaks)
  set2 <- metrics_set2(z, rn, nr, 2, threshold, 0.5, 7, breaks, c(4, 3, 2, 3))

  expect_legacy(set1, legacy$metrics_set1(z, 2, threshold, 0.5, 7, breaks))
  expect_legacy(set2, legacy$metrics_set2(z, rn, nr, 2, threshold, 0.5, 7, breaks,
                                         c(4, 3, 2, 3)))
  expect_identical(set2[seq_along(set1)], set1)
  expect_identical(set1[names(metrics_lad(z))], metrics_lad(z, zmin = 2))
  expect_identical(set1[names(metrics_interval(z, breaks))], metrics_interval(z, breaks, 2))
  expect_identical(tail(set2, 4), list(n_return_2 = NA_integer_, n_return_3 = 3L,
                                      n_return_3 = 3L, n_return_4 = 1L))
  expect_identical(set2[c("n_first", "n_last", "p_last")],
                   list(n_first = 3L, n_last = 2L, p_last = 40))

  # Enough retained heights for all three profile calculations to use sorted ranks.
  z <- rep(z, 5)
  rn <- rep(rn, 5)
  nr <- rep(nr, 5)
  native1 <- lidRmetrics:::native_metric_set(z, 2, threshold, 0.5, 7, breaks)
  native2 <- lidRmetrics:::native_metric_set(z, 2, threshold, 0.5, 7, breaks,
                                             TRUE, rn, nr, NULL)
  expect_identical(native1, metrics_set1(z, 2, threshold, 0.5, 7, breaks))
  expect_identical(native2, metrics_set2(z, rn, nr, 2, threshold, 0.5, 7, breaks, NULL))
  expect_legacy(native2, legacy$metrics_set2(z, rn, nr, 2, threshold, 0.5, 7, breaks, NULL))
})

test_that("integrated sets preserve short inputs and wrapper fallbacks", {
  skip_if_not_installed("Lmoments")
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"), correct_echo2 = TRUE)
  for (z in list(integer(), 2L, c(2L, 6L), rep(2, 6), rep(6L, 6),
                 setNames(as.double(0:6), letters[1:7]))) {
    n <- length(z)
    rn <- rep_len(c(0L, 1L, 3L), n)
    nr <- rep_len(c(1L, 1L, 3L), n)
    for (cutoff in c(NA, 2, 10)) {
      expect_legacy(metrics_set1(z, cutoff, dz = 0.7, zintervals = 2),
                    legacy$metrics_set1(z, cutoff, dz = 0.7, zintervals = 2))
      expect_legacy(metrics_set2(z, rn, nr, cutoff, dz = 0.7, zintervals = 2),
                    legacy$metrics_set2(z, rn, nr, cutoff, dz = 0.7, zintervals = 2))
    }
  }

  z <- 0:7
  for (rn in list(c(0, 1, 3, 3, 1, 3, 1, 3), c(-1, 1.5, 16, 1, 3, 1, 3, 1))) {
    nr <- rep(3, length(z))
    for (requested in list(NULL, c(3, 1, 2, 1), c(1.5, 3))) {
      expect_legacy(metrics_set2(z, rn, nr, KeepReturns = requested),
                    legacy$metrics_set2(z, rn, nr, KeepReturns = requested))
    }
  }
  expect_legacy(metrics_set2(z, 1:2, c(2, 2)),
                legacy$metrics_set2(z, 1:2, c(2, 2)))
  expect_error(metrics_set2(z, rep(1L, 8), rep(1L, 8), zmin = 10, KeepReturns = NULL),
               "No return numbers to report")
  expect_error(metrics_set2(z, rep(1L, 8), rep(1L, 8), zintervals = c(3, 2),
                            KeepReturns = 11), "strictly increasing")

  old <- options(scipen = -9L)
  on.exit(options(old))
  rn <- rep(c(1L, 3L), 4)
  nr <- rep(3L, 8)
  keep <- c(3, 1.5, 2, 10)
  expect_identical(tail(metrics_set2(z, rn, nr, KeepReturns = keep), length(keep)),
                   metrics_echo2(rn, keep))
})

test_that("a public custom combination with set 2 matches the reference raster", {
  skip_if_not_installed("Lmoments")
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"), correct_echo2 = TRUE)
  points <- metric_points()
  keep <- !(points$x > 4 & points$y > 4)
  las <- suppressMessages(metric_las(lapply(points, function(values) values[keep])))
  old <- options(lidRmetrics.legacy = legacy)
  on.exit(options(old))
  actual <- ~c(lidRmetrics::metrics_set2(Z, ReturnNumber, NumberOfReturns,
                                        zmin = 2, dz = 0.5, KeepReturns = c(3, 1)),
               lidRmetrics::metrics_interval(Z, zintervals = 2))
  reference <- ~c(getOption("lidRmetrics.legacy")$metrics_set2(
    Z, ReturnNumber, NumberOfReturns, zmin = 2, dz = 0.5, KeepReturns = c(3, 1)),
    getOption("lidRmetrics.legacy")$metrics_interval(Z, zintervals = 2))
  expect_legacy(lidR::cloud_metrics(las, actual), lidR::cloud_metrics(las, reference))
  expect_legacy(
    raster_metrics(lidR::pixel_metrics(las, actual, res = 4, pkg = "terra")),
    raster_metrics(lidR::pixel_metrics(las, reference, res = 4, pkg = "terra"))
  )
})
