test_that("cloud metrics support formulas, shortcuts and custom combinations", {
  las <- suppressMessages(metric_las(metric_points()))
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  custom <- function(z) c(metrics_basic(z), metrics_percentiles(z, zmin = 5))
  old_options <- options(lidRmetrics.legacy = legacy)
  on.exit(options(old_options), add = TRUE)

  expect_identical(lidR::cloud_metrics(las, .metrics_basic), metrics_basic(las$Z))
  expect_identical(lidR::cloud_metrics(las, ~c(
    lidRmetrics::metrics_basic(Z), lidRmetrics::metrics_percentiles(Z, zmin = 5)
  )), custom(las$Z))
  expect_legacy(lidR::cloud_metrics(las, .metrics_percentiles),
                lidR::cloud_metrics(las, legacy_formula(legacy$.metrics_percentiles)))
})

test_that("pixel metrics preserve bands, geometry, missing cells and formula shortcuts", {
  attached <- "package:lidR" %in% search()
  if (!attached) suppressWarnings(suppressPackageStartupMessages(library(lidR)))
  on.exit(if (!attached) detach("package:lidR"), add = TRUE)
  old <- lidR::get_lidr_threads()
  lidR::set_lidr_threads(1L)
  on.exit(lidR::set_lidr_threads(old), add = TRUE)

  points <- metric_points()
  keep <- !(points$x > 4 & points$y > 4)
  las <- suppressMessages(metric_las(lapply(points, function(values) values[keep])))
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"), correct_echo2 = TRUE)
  old_options <- options(lidRmetrics.legacy = legacy)
  on.exit(options(old_options), add = TRUE)
  raster <- lidR::pixel_metrics(las, .metrics_basic, res = 4, pkg = "terra")
  counts <- terra::values(raster[["n"]])[, 1]
  expect_equal(sort(counts[!is.na(counts)]), rep(16, 3))
  expect_equal(sum(is.na(counts)), 1)
  expect_legacy(raster_metrics(raster), raster_metrics(lidR::pixel_metrics(
    las, legacy_formula(legacy$.metrics_basic), res = 4, pkg = "terra"
  )))

  skip_if_not_installed("Lmoments")
  skip_if_not_installed("geometry")
  for (metric in paste0(".metrics_set", 1:3)) {
    expect_legacy(
      raster_metrics(lidR::pixel_metrics(las, getExportedValue("lidRmetrics", metric),
                                       res = 4, pkg = "terra")),
      raster_metrics(lidR::pixel_metrics(las, legacy_formula(legacy[[metric]]),
                                       res = 4, pkg = "terra")),
      metric
    )
  }
})

test_that("texture accepts an alternate canopy algorithm and GLCM options", {
  skip_if_not_installed("ForestTools", minimum_version = "0.2.5")
  points <- metric_points()
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  actual <- with(points, metrics_texture(x, y, z, 1, chm_algorithm = lidR::p2r(), n_grey = 8))
  expected <- with(points, legacy$metrics_texture(x, y, z, 1,
                                                chm_algorithm = lidR::p2r(), n_grey = 8))
  expect_true(length(actual) > 0L)
  expect_legacy(actual, expected)
  expect_identical(with(points, metrics_texture(x, y, z, 1, zmin = 100)), list())
})
