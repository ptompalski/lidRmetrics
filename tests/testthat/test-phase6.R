test_that("default texture matches a hand-computed vertical co-occurrence matrix", {
  skip_if_not_installed("ForestTools", minimum_version = "1.0.3")
  old <- options(lidR.raster.default = "terra")
  on.exit(options(old))
  # The two vertical pairs each join grey levels 0 and 31.
  actual <- metrics_texture(c(0.1, 1.1, 0.1, 1.1), c(0.1, 0.1, 1.1, 1.1),
                            c(0, 0, 1, 1), 1)
  expected <- list(glcm_contrast = 31^2, glcm_dissimilarity = 31,
                   glcm_homogeneity = 1 / (1 + 31^2), glcm_ASM = 0.5,
                   glcm_entropy = log(2), glcm_mean = 15.5,
                   glcm_variance = 15.5^2, glcm_correlation = -1)
  # Older GLCMTextures versions report additional statistics such as sum average.
  expect_equal(actual[names(expected)], expected, tolerance = 1e-12)
})

test_that("default texture preserves the CHM grid, height rounding and cutoff", {
  skip_if_not_installed("ForestTools", minimum_version = "0.2.5")
  old <- options(lidR.raster.default = "terra")
  on.exit(options(old))
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  grid <- expand.grid(x = -2:2, y = -2:2)
  z <- rep(c(-0.0005, 0.0015, 2, 2.00001, 4, 7.1015), length.out = nrow(grid))
  x <- as.double(c(grid$x, -0.5, 0.5, 0))
  y <- as.double(c(grid$y, 0.5, -0.5, 0))
  z <- c(z, 7, 11, 2)
  for (pixel_size in c(0.25, 0.5, 1, 2.5)) {
    for (zmin in c(NA, 2, 100)) {
      args <- list(x = x * pixel_size + 500000, y = y * pixel_size + 5200000,
                   z = z, pixel_size = pixel_size, zmin = zmin)
      expect_legacy(do.call(metrics_texture, args), do.call(legacy$metrics_texture, args))
    }
  }
  flat <- list(x = x, y = y, z = rep(3, length(z)), pixel_size = 1)
  expect_legacy(do.call(metrics_texture, flat), do.call(legacy$metrics_texture, flat))
  expect_identical(do.call(metrics_texture, flat)$glcm_correlation, NaN)
  holes <- list(x = c(0.1, 3.1, 0.1, 3.1), y = c(0.1, 0.1, 3.1, 3.1),
                z = c(1, 4, 7, 10), pixel_size = 1)
  expect_legacy(do.call(metrics_texture, holes), do.call(legacy$metrics_texture, holes))
})

test_that("native canopy heights match lidR's raster cell by cell", {
  if (!as.character(getNamespaceVersion("lidR")) %in% c("4.3.3", "4.3.4")) {
    skip("Canopy grid layouts verified for lidR 4.3.3 and 4.3.4")
  }
  grid <- expand.grid(x = -2:2, y = -2:2)
  x <- c(grid$x + 0.1, -1, 0, 1, 2, 0, 0, 3.5)
  y <- c(grid$y + 0.1, 2, 1, 0, -1, 0, 0, 3.5)
  z <- c(seq_len(nrow(grid)) / 1000 + 1, 7.0014, 7.0015, 7.0016, 8, 9, 9, 0)
  for (offset in c(0, 5200000)) {
    for (size in c(0.25, 0.5, 1, 2)) {
      data <- data.table::data.table(X = x * size + offset, Y = y * size + offset, Z = z)
      retained <- data[data$Z > 0, ]
      las <- lidR::LAS(retained, header = rlas::header_create(retained), check = FALSE)
      expected <- lidR::rasterize_canopy(las, size, lidR::p2r(), pkg = "terra")
      actual <- lidRmetrics:::texture_canopy_cpp(data$X, data$Y, data$Z, size, 0)
      expect_identical(c(actual$rows, actual$columns), as.integer(dim(expected)[1:2]))
      expect_identical(round(actual$heights, 3), terra::values(expected, mat = FALSE))
    }
  }
  expect_null(lidRmetrics:::texture_canopy_cpp(x, y, z, 1, NA_real_))
  expect_null(lidRmetrics:::texture_canopy_cpp(x, y, z, 0.3, 0))
})

test_that("native GLCM matches default ForestTools quantization and metrics", {
  skip_if_not_installed("ForestTools", minimum_version = "1.0.3")
  if (!identical(as.character(getNamespaceVersion("ForestTools")), "1.0.3") ||
      !identical(as.character(getNamespaceVersion("GLCMTextures")), "0.6.3")) {
    skip("ForestTools 1.0.3 and GLCMTextures 0.6.3 defaults")
  }
  for (heights in list(c(seq(0, 1, length.out = 33L), 0),
                       rep(4, 34L), rep(c(-1, 0, 0, 17), length.out = 34L),
                       c(seq(0, 1, length.out = 33L) + 1e-15, 0))) {
    img <- terra::rast(nrows = 2L, ncols = 17L, vals = heights)
    expected <- as.list(ForestTools::glcm(img))
    expect_legacy(lidRmetrics:::texture_from_heights(heights, 17L), expected)
  }
  expect_null(lidRmetrics:::texture_glcm_cpp(1:4, 4L))
  expect_null(lidRmetrics:::texture_glcm_cpp(c(1L, NA_integer_), 1L))
})

test_that("custom canopy algorithms and GLCM arguments retain the legacy path", {
  skip_if_not_installed("ForestTools", minimum_version = "0.2.5")
  old <- options(lidR.raster.default = "terra")
  on.exit(options(old))
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  points <- metric_points()
  args <- c(points[c("x", "y", "z")], list(pixel_size = 1))
  custom <- function(las, layout) rep_len(c(1, 6, 3), length(layout[[1L]]))
  attributes(custom) <- attributes(lidR::p2r())
  las <- suppressMessages(metric_las(points))
  image <- lidR::rasterize_canopy(las, 1, lidR::p2r(), pkg = "terra")
  segs <- terra::setValues(image, rep_len(1:2, terra::ncell(image)))
  for (options in list(list(chm_algorithm = custom),
                       list(chm_algorithm = lidR::p2r(), n_grey = 8L, angle = c(1, 0)),
                       list(n_grey = 16, angle = list(c(1, 0), c(1, 1))),
                       list(chm_algorithm = lidR::p2r(), segs = segs),
                       list(discretize_range = c(2, 12)), list(angle = "invalid"))) {
    call <- c(args, options)
    expect_legacy(do.call(metrics_texture, call), do.call(legacy$metrics_texture, call))
  }
  expect_identical(do.call(metrics_texture, c(args, list(angle = "invalid"))), list())
})

test_that("texture formulas preserve cloud and raster results", {
  skip_if_not_installed("ForestTools", minimum_version = "0.2.5")
  old <- options(lidR.raster.default = "terra", lidRmetrics.legacy =
                   legacy_metrics(test_path("fixtures", "legacy", "R")))
  on.exit(options(old))
  legacy <- getOption("lidRmetrics.legacy")
  las <- suppressMessages(metric_las(metric_points()))
  expect_legacy(lidR::cloud_metrics(las, .metrics_texture),
                lidR::cloud_metrics(las, legacy_formula(legacy$.metrics_texture)))
  actual <- ~c(lidRmetrics::metrics_texture(X, Y, Z, 0.5, zmin = 2), list(points = length(Z)))
  expected <- ~c(getOption("lidRmetrics.legacy")$metrics_texture(X, Y, Z, 0.5, zmin = 2),
                 list(points = length(Z)))
  expect_legacy(raster_metrics(lidR::pixel_metrics(las, actual, res = 4, pkg = "terra")),
                raster_metrics(lidR::pixel_metrics(las, expected, res = 4, pkg = "terra")))
})
