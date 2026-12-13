# Run from the repository root with the package to measure first on R_LIBS.
source("benchmarks/cases.R")
source("tests/testthat/helper-reference.R")
suppressPackageStartupMessages(library(lidR))
lidR::set_lidr_threads(1L)
data.table::setDTthreads(1L)
options(lidR.raster.default = "terra")

measure <- function(run, repeats) {
  invisible(run())
  result <- bench::mark(run(), iterations = repeats, check = FALSE,
                        filter_gc = FALSE, memory = capabilities("profmem"))
  elapsed <- as.numeric(result$time[[1L]])
  stopifnot(length(elapsed) == repeats)
  c(repeats = repeats, median_s = stats::median(elapsed), iqr_s = stats::IQR(elapsed),
    min_s = min(elapsed), max_s = max(elapsed), r_bytes = as.numeric(result$mem_alloc))
}

profile_vector <- function(density, pixel_size, repeats = 15L) {
  points <- benchmark_points(density, side = 20, seed = 8101L)
  construct_las <- function() {
    data <- data.table::data.table(X = points$x, Y = points$y, Z = points$z)
    lidR::LAS(data, header = rlas::header_create(data), check = FALSE)
  }
  las <- construct_las()
  p2r <- lidR::p2r()
  p2r_fill <- lidR::p2r(na.fill = lidR::knnidw())
  canopy <- function() lidR::rasterize_canopy(las, res = pixel_size, algorithm = p2r_fill)
  canopy_max <- function() lidR::rasterize_canopy(las, res = pixel_size, algorithm = p2r)
  raw <- canopy()
  zero_fill <- function() {
    # Copy before replacing values so trials always start with the same image.
    image <- terra::deepcopy(raw)
    image[is.na(image)] <- 0
    image
  }
  image <- zero_fill()
  glcm <- function() as.list(ForestTools::glcm(image))
  wrapper <- function() with(points, lidRmetrics::metrics_texture(x, y, z, pixel_size))
  differences <- metric_differences(wrapper(), glcm())
  stopifnot(length(differences$failures) == 0L)

  stages <- list(construct_las = construct_las, canopy_max = canopy_max,
                 canopy_knnidw = canopy, zero_fill = zero_fill, glcm = glcm,
                 wrapper = wrapper)
  times <- do.call(rbind, lapply(stages, measure, repeats = repeats))
  data.frame(dataset = "synthetic", density, pixel_size, points = length(points$z),
             empty_chm_cells = sum(is.na(terra::values(canopy_max()))),
             chm_cells = terra::ncell(raw), stage = rownames(times), times, row.names = NULL,
             max_abs_diff = differences$max_abs)
}

profile_raster <- function(las, pixel_size, repeats = 5L) {
  reference <- legacy_metrics("tests/testthat/fixtures/legacy/R")
  options(lidRmetrics.legacy = reference)
  candidate <- substitute(~lidRmetrics::metrics_texture(X, Y, Z, size), list(size = pixel_size))
  expected <- substitute(~getOption("lidRmetrics.legacy")$metrics_texture(X, Y, Z, size),
                         list(size = pixel_size))
  run <- function(formula) lidR::pixel_metrics(las, formula, res = 20, pkg = "terra")
  compare <- function(formula) without_warnings(raster_metrics(run(stats::as.formula(formula))))
  actual <- compare(candidate)
  legacy <- compare(expected)
  differences <- metric_differences(actual$value, legacy$value)
  stopifnot(length(differences$failures) == 0L, identical(actual$warnings, legacy$warnings))
  timing <- measure(function() without_warnings(run(stats::as.formula(candidate))), repeats = repeats)
  data.frame(dataset = "Megaplot", density = NA_real_, pixel_size, points = nrow(las@data),
             empty_chm_cells = NA_integer_, chm_cells = NA_integer_,
             stage = "pixel_metrics", as.list(timing), max_abs_diff = differences$max_abs)
}

grid <- expand.grid(density = c(5, 100), pixel_size = c(1, 0.25))
vectors <- do.call(rbind, Map(profile_vector, grid$density, grid$pixel_size))
las <- lidR::readLAS(system.file("extdata", "Megaplot.laz", package = "lidR"), select = "xyz")
rasters <- do.call(rbind, lapply(grid$pixel_size[!duplicated(grid$pixel_size)],
                                function(size) profile_raster(las, size)))
results <- rbind(vectors, rasters)
dir.create("benchmarks/results", recursive = TRUE, showWarnings = FALSE)
output <- tempfile("texture-profile-", tmpdir = "benchmarks/results")
dir.create(output)
utils::write.csv(results, file.path(output, "profile.csv"), row.names = FALSE)
writeLines(c(
  paste("UTC:", format(Sys.time(), tz = "UTC", usetz = TRUE)),
  paste("Installed revision:", Sys.getenv("LIDRMETRICS_BENCH_REVISION", unset = "unspecified")),
  paste("CPU:", Sys.getenv("LIDRMETRICS_BENCH_CPU", unset = "unspecified")),
  "One lidR thread and one data.table thread. Synthetic 20 m plots, seed 8101.",
  "Megaplot is preloaded and grouped at 20 m. Texture uses default GLCM arguments.",
  "R allocations from bench::mark; timed trials include garbage collection when it occurs.",
  capture.output(print(utils::sessionInfo()))
), file.path(output, "metadata.txt"))
print(results, row.names = FALSE, digits = 4)
message("Results: ", output)
