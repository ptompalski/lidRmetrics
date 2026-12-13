test_that("individual metrics agree with the pinned R source", {
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  points <- metric_points()
  candidate <- asNamespace("lidRmetrics")
  metrics <- c(
    "basic", "percentiles", "percabove", "dispersion", "canopydensity",
    "lad", "interval", "echo", "kde", "HOME", "voxels"
  )
  if (requireNamespace("Lmoments", quietly = TRUE)) metrics <- c(metrics, "Lmoments")
  if (requireNamespace("geometry", quietly = TRUE)) metrics <- c(metrics, "rumple")
  if (requireNamespace("ForestTools", quietly = TRUE)) metrics <- c(metrics, "texture")

  # The documented legacy usage attaches lidR for LAS, entropy and VCI.
  attached <- "package:lidR" %in% search()
  if (!attached) suppressWarnings(suppressPackageStartupMessages(library(lidR)))
  on.exit(if (!attached) detach("package:lidR"), add = TRUE)

  for (metric in paste0("metrics_", metrics)) {
    args <- points[intersect(names(formals(legacy[[metric]])), names(points))]
    if ("pixel_size" %in% names(formals(legacy[[metric]]))) args$pixel_size <- 1
    expect_legacy(do.call(candidate[[metric]], args), do.call(legacy[[metric]], args), metric)
    args$zmin <- 2
    expect_legacy(do.call(candidate[[metric]], args), do.call(legacy[[metric]], args), metric)
  }
  expect_legacy(metrics_echo2(points$ReturnNumber), legacy$metrics_echo2(points$ReturnNumber))

  for (z in list(numeric(), 2, c(1, 2), rep(2, 6), c(-3, -1, 0, 3, 6))) {
    for (metric in paste0("metrics_", c("basic", "percentiles", "dispersion", "lad", "kde"))) {
      expect_legacy(candidate[[metric]](z), legacy[[metric]](z), metric)
    }
    if (requireNamespace("Lmoments", quietly = TRUE)) {
      expect_legacy(metrics_Lmoments(z), legacy$metrics_Lmoments(z), "Lmoments")
    }
  }
  for (z in list(c(NA_real_, 1, 2), c(-Inf, 0, 2, Inf))) {
    expect_legacy(metrics_basic(z), legacy$metrics_basic(z), "basic non-finite heights")
    expect_legacy(candidate$metrics_interval(z), legacy$metrics_interval(z), "interval non-finite heights")
  }
  options <- list(z = points$z, kernel = "epanechnikov", bw = 1, n = 128, npeaks = 2)
  expect_legacy(do.call(metrics_kde, options), do.call(legacy$metrics_kde, options), "KDE options")
  duplicates <- list(x = c(-2.25, -2.25, -1.25, 3.25), y = c(0.25, 0.25, 2.75, 3.25),
                     z = c(1.75, 1.75, 2, 4.25), vox_size = 0.5)
  expect_legacy(do.call(metrics_voxels, duplicates), do.call(legacy$metrics_voxels, duplicates),
                "offset voxel grid and duplicate points")
})

test_that("metric sets preserve composition and legacy parameter forwarding", {
  skip_if_not_installed("Lmoments")
  skip_if_not_installed("geometry")
  attached <- "package:lidR" %in% search()
  if (!attached) suppressWarnings(suppressPackageStartupMessages(library(lidR)))
  on.exit(if (!attached) detach("package:lidR"), add = TRUE)

  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"), correct_echo2 = TRUE)
  candidate <- asNamespace("lidRmetrics")
  points <- metric_points()
  for (metric in paste0("metrics_set", 1:3)) {
    args <- points[intersect(names(formals(legacy[[metric]])), names(points))]
    args <- c(args, list(zmin = 2, dz = 2, zintervals = c(0, 5, 12)))
    expect_legacy(do.call(candidate[[metric]], args), do.call(legacy[[metric]], args), metric)
  }
  set <- do.call(metrics_set3, c(points, list(zmin = 2, dz = 2)))
  expect_equal(set$rumple, with(points, metrics_rumple(x, y, z, 1)$rumple))
  expect_equal(set$lad_sum, metrics_lad(points$z, zmin = 2)$lad_sum)
  expect_false(isTRUE(all.equal(set$lad_sum, metrics_lad(points$z, zmin = 2, dz = 2)$lad_sum)))
})
