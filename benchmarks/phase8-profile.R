# Run from the repository root with either Phase 7 or Phase 8 installed.
source("benchmarks/cases.R")
source("tests/testthat/helper-reference.R")

args <- commandArgs(trailingOnly = TRUE)
output <- tempfile("phase8-profile-", tmpdir = "benchmarks/results")
dir.create(output, recursive = TRUE)
revision <- Sys.getenv("LIDRMETRICS_BENCH_REVISION", unset = "unspecified")
native <- function(name) utils::getFromNamespace(name, "lidRmetrics")

measure <- function(level, points, size, stage, run, repeats = 30L) {
  invisible(run())
  mark <- bench::mark(run(), iterations = repeats, check = FALSE,
                      filter_gc = FALSE, memory = capabilities("profmem"))
  times <- as.numeric(mark$time[[1L]])
  data.frame(level, points, size, stage, repeats = length(times), median_s = median(times),
             iqr_s = IQR(times), r_alloc_bytes = as.numeric(mark$mem_alloc))
}

texture <- function(p, size) lidRmetrics::metrics_texture(p$x, p$y, p$z, size)

if (length(args)) {
  # Exercise texture before any optional backend or lidR namespace has loaded.
  stopifnot(length(args) == 1L, args %in% c("dense", "gapped"))
  dense <- args == "dense"
  p <- benchmark_points(if (dense) 100 else 5, side = 20, seed = 8101L)
  size <- if (dense) 1 else 0.25
  stopifnot(requireNamespace("lidRmetrics", quietly = TRUE),
            !any(c("lidR", "ForestTools", "GLCMTextures") %in% loadedNamespaces()))
  elapsed <- system.time(actual <- texture(p, size))[["elapsed"]]
  legacy <- legacy_metrics("tests/testthat/fixtures/legacy/R")
  expected <- legacy$metrics_texture(p$x, p$y, p$z, size)
  diff <- metric_differences(actual, expected)
  stopifnot(length(expected) > 0L, !length(diff$failures))
  results <- data.frame(level = "texture-cold", points = length(p$z), size, stage = "public",
                        repeats = 1L, median_s = elapsed, iqr_s = NA_real_,
                        r_alloc_bytes = NA_real_, max_abs_diff = diff$max_abs)
} else {
  lidR::set_lidr_threads(1L)
  data.table::setDTthreads(1L)
  round_any <- utils::getFromNamespace("round_any", "lidR")
  triangle_info <- utils::getFromNamespace("C_tinfo", "lidR")
  rumple_area <- if (exists("rumple_area_cpp", asNamespace("lidRmetrics"), inherits = FALSE)) {
    native("rumple_area_cpp")
  } else {
    function(mesh, xyz) {
      areas <- triangle_info(mesh, xyz)
      sum(areas[, 5L]) / sum(areas[, 6L])
    }
  }
  set3 <- function(p, size) do.call(lidRmetrics::metrics_set3,
                                     c(p, list(pixel_size = size, vox_size = size)))
  profile <- function(density, size) {
    p <- benchmark_points(density, side = 20, seed = 8101L)
    z <- p$z
    n <- length(z)
    z_range <- range(z)
    canopy_step <- diff(z_range) / 10
    dispersion_end <- ceiling(z_range[2L])
    selected <- native("rumple_indices_cpp")(p$x, p$y, z, size)
    xyz <- cbind(p$x[selected], p$y[selected], z[selected])
    triangulate <- function() suppressMessages(geometry::delaunayn(xyz[, 1:2], options = "QbB"))
    mesh <- triangulate()
    curve <- stats::density(z, bw = 2)
    rounded <- lapply(p[c("x", "y", "z")], round_any, size)
    occupied <- unique(as.data.frame(rounded))
    bounds <- lapply(occupied, range)
    voxel_axes <- function() lapply(bounds, function(x) seq(x[1L], x[2L], by = size))
    axes <- voxel_axes()
    geometry <- data.table::data.table(X = p$x, Y = p$y, Z = z)
    las <- lidR::LAS(geometry, header = rlas::header_create(geometry), check = FALSE)
    rasterize <- function(fill) lidR::rasterize_canopy(las, size, lidR::p2r(na.fill = fill))
    fill <- lidR::knnidw()
    canopies <- if (identical(as.character(getNamespaceVersion("lidR")), "4.3.3") &&
                    exists("texture_canopy_heights", asNamespace("lidRmetrics"), inherits = FALSE)) {
      grid <- native("texture_canopy_cpp")(p$x, p$y, z, size, NA_real_, TRUE)
      list(texture_centres = function() native("texture_canopy_heights")(grid, p$x, p$y, z,
                                                                           size, NA_real_))
    }
    stages <- c(list(
      rumple_select = function() native("rumple_indices_cpp")(p$x, p$y, z, size),
      rumple_qhull = triangulate,
      rumple_area = function() rumple_area(mesh, xyz),
      rumple_public = function() lidRmetrics::metrics_rumple(p$x, p$y, z, size),
      kde_density = function() stats::density(z, bw = 2),
      kde_peaks = function() native("density_peak_indices")(curve),
      kde_public = function() lidRmetrics::metrics_kde(z),
      canopy_breaks = function() seq(z_range[1L], z_range[2L], by = canopy_step),
      dispersion_breaks = function() seq(0, dispersion_end, by = 1),
      lad_breaks = function() native("lad_breaks")(z_range[1L], z_range[2L], 1, 2),
      voxel_rounding = function() lapply(p[c("x", "y", "z")], round_any, size),
      voxel_axes = voxel_axes,
      voxel_r_histogram = function() native("voxel_histogram")(occupied$z, axes$z),
      voxel_public = function() lidRmetrics::metrics_voxels(p$x, p$y, z, size),
      texture_maxima = function() rasterize(NULL),
      texture_interpolation = function() rasterize(fill),
      texture_public = function() texture(p, size),
      set3_public = function() set3(p, size)
    ), canopies)
    do.call(rbind, lapply(names(stages), function(stage) {
      measure("vector", n, size, stage, stages[[stage]])
    }))
  }

  cases <- expand.grid(density = c(5, 100), size = c(1, 0.25))
  results <- do.call(rbind, Map(profile, cases$density, cases$size))
}

utils::write.csv(results, file.path(output, "profile.csv"), row.names = FALSE)
writeLines(c(paste("Installed revision:", revision),
             paste("CPU:", Sys.getenv("LIDRMETRICS_BENCH_CPU", unset = "unspecified")),
             "Seed 8101; 20 m plots. Warm mode uses one lidR and one data.table thread.",
             capture.output(utils::sessionInfo())), file.path(output, "metadata.txt"))
message("Results: ", output)
