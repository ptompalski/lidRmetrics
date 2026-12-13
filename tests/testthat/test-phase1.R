test_that("HOME matches the legacy selection and storage type at difficult ties", {
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  expect_identical(metrics_HOME(c(1, 1, 2, 3), c(1, 0, 1, 0)), list(HOME = 2))
  cases <- list(
    list(z = c(1L, 1L, 2L), i = c(3L, 1L, 1L)),
    list(z = c(1, 1, 1, 2, 2, 3), i = c(4, 1, 7, -1, 8, 4)),
    list(z = c(1, 2, 3, 4), i = c(1e16, 1, -1e16, 1)),
    list(z = c(NA_real_, 1, 2), i = c(3L, 1L, 3L), zmin = 0),
    list(z = c(1, 2, NA_real_), i = c(0, 2, 0)),
    list(z = c(1, 2, 3), i = c(1, Inf, 2)),
    list(z = 1:3, i = c(1L, NA_integer_, 1L)),
    list(z = 1:3, i = c(.Machine$integer.max, 1L, 1L)),
    list(z = 1:4, i = c(1L, 3L)),
    list(z = c(a = 1, b = 2), i = c(1L, 3L)),
    list(z = integer(), i = integer()),
    list(z = 1:2, i = 5:6, zmin = 2)
  )
  for (args in cases) {
    actual <- without_warnings(do.call(metrics_HOME, args))
    expected <- without_warnings(do.call(legacy$metrics_HOME, args))
    expect_identical(actual, expected)
  }
})

test_that("basic matches legacy moments across types and scales", {
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  cases <- list(
    list(z = c(-2L, 0L, 2L, 3L), zmin = -2L),
    list(z = 3L),
    list(z = rep(3L, 5)),
    list(z = setNames(c(-2, 0, 3), c("a", "b", "c"))),
    list(z = 1e12 + c(-0.015, 0, 0.008, 0.017)),
    list(z = 1e16 + c(-4, 0, 2, 2)),
    list(z = c(1e16, 1, -1e16, 1)),
    list(z = c(1e-155, -2e-155, 3e-155)),
    list(z = c(-1e155, 0, 1e155)),
    list(z = c(-.Machine$double.xmax, .Machine$double.xmax)),
    list(z = c(1L, NA_integer_, 2L), zmin = 1L),
    list(z = c(NaN, 0, Inf), zmin = -Inf),
    list(z = numeric()),
    list(z = c(-1, 0), zmin = 0)
  )
  for (args in cases) {
    expect_legacy(do.call(metrics_basic, args), do.call(legacy$metrics_basic, args))
  }
})

test_that("voxel metrics preserve rounded coordinates and the grid union", {
  legacy <- legacy_metrics(test_path("fixtures", "legacy", "R"))
  cases <- list(
    list(x = c(0.3, 0.4, 0.45, 0.55, 0.6, 0.6),
         y = c(-0.25, -0.25, -0.15, -0.05, 0.1, 0.1),
         z = c(-0.25, 0.1, 0.15, 0.3, 0.45, 0.45), vox_size = 0.1),
    list(x = 633811 + c(-0.45, 0.15, 0.15, 0.75, 0.75, 0.75),
         y = 5393123 + c(-0.45, -0.15, -0.15, 0.75, 0.75, 0.75),
         z = c(-0.45, -0.15, 0.15, 0.15, 0.45, 0.45), vox_size = 0.3),
    list(x = c(0, 0, 0, 0), y = c(0, 0, 0, 0),
         z = c(-0.6, -0.3, 0.3, 0.9), vox_size = 0.3, zmin = -0.3),
    list(x = c(0L, 0L, 0L), y = c(0L, 0L, 0L), z = 1:3),
    list(x = c(0, 1, 2), y = c(0, 0, 0), z = rep(-2, 3)),
    list(x = c(0, 0), y = c(0, 0), z = c(0, 1)),
    list(x = c(0, 0.5), y = c(0, 0.5), z = c(0, 0.49), vox_size = 1, zmin = 0),
    list(x = numeric(), y = numeric(), z = numeric()),
    list(x = 0, y = c(0, 1), z = c(0, 3))
  )
  for (index in seq_along(cases)) {
    args <- cases[[index]]
    expect_legacy(do.call(metrics_voxels, args), do.call(legacy$metrics_voxels, args),
                  paste("voxel case", index))
  }
  # The fixture's data.table subset dispatch differs from that of the
  # installed pinned package, which kept the filtered NA row.
  expect_identical(metrics_voxels(0:2, rep(0, 3), c(0, NA_real_, 3), zmin = 0)$vn, 2L)
})

test_that("voxel filling ratios count a large grid without expanding it", {
  out <- metrics_voxels(c(0, 1000), c(0, 1000), c(0, 100))
  expect_identical(out$vn, 2L)
  expect_equal(out$vFRall, 2 / (1001^2 * 101) * 100)
  expect_equal(out$vFRcanopy, 2 / 102 * 100)
  expect_equal(out$OpenGapSpace, 100 / 202 * 100)
  expect_equal(out$ClosedGapSpace, 100 / 202 * 100)
  expect_equal(out$Euphotic, 2 / 202 * 100)
  expect_identical(out$Oligophotic, NA_real_)
})

test_that("namespace regeneration preserves the interval entry points", {
  expect_true(all(c("metrics_interval", ".metrics_interval") %in%
                    getNamespaceExports("lidRmetrics")))
})

test_that("calling the native metrics does not initialize R's random seed", {
  seed <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (!is.null(seed)) {
      assign(".Random.seed", seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  if (!is.null(seed)) rm(".Random.seed", envir = .GlobalEnv)

  metrics_basic(c(0, 2, 4))
  metrics_HOME(c(0, 2, 4), 1:3)
  metrics_voxels(c(0, 2, 4), c(0, 0, 0), c(0, 2, 4))
  expect_false(exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
})
