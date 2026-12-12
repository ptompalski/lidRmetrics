# Run from the repository root using the installed Phase 5A package.
source("benchmarks/cases.R")
suppressPackageStartupMessages(library(lidR))
lidR::set_lidr_threads(1L)
data.table::setDTthreads(1L)

measure <- function(run, repeats = 15L) {
  invisible(run())
  timing <- bench::mark(run(), iterations = repeats, check = FALSE,
                        filter_gc = FALSE, memory = capabilities("profmem"))
  elapsed <- as.numeric(timing$time[[1L]])
  stopifnot(length(elapsed) == repeats)
  c(repeats = repeats, median_s = stats::median(elapsed), iqr_s = stats::IQR(elapsed),
    min_s = min(elapsed), max_s = max(elapsed), r_bytes = as.numeric(timing$mem_alloc))
}

# This diagnostic uses lidR's internal area routine only to time the same work
# as the public numeric scorer with triangulation already complete.
triangle_info <- utils::getFromNamespace("C_tinfo", "lidR")
native_indices <- utils::getFromNamespace("rumple_indices_cpp", "lidRmetrics")
profile_case <- function(density, pixel_size) {
  points <- benchmark_points(density, side = 20, seed = 8101L)
  construct_las <- function() {
    fresh <- data.table::data.table(X = points$x, Y = points$y, Z = points$z)
    lidR::LAS(fresh, header = rlas::header_create(fresh), check = FALSE)
  }
  las <- construct_las()
  decimate <- function() lidR::decimate_points(las, lidR::highest(pixel_size))
  top <- decimate()
  select <- function() native_indices(points$x, points$y, points$z, pixel_size)
  indices <- select()
  stopifnot(identical(points$x[indices], top$X), identical(points$y[indices], top$Y),
            identical(points$z[indices], top$Z))

  score <- function() lidR::rumple_index(top$X, top$Y, top$Z)
  copy_xyz <- function() cbind(top$X, top$Y, top$Z)
  xyz <- copy_xyz()
  triangulate <- function() suppressMessages(geometry::delaunayn(xyz[, 1:2], options = "QbB"))
  triangles <- triangulate()
  score_areas <- function() {
    areas <- triangle_info(triangles, xyz)
    sum(areas[, 5]) / sum(areas[, 6])
  }
  wrapper <- function() lidRmetrics::metrics_rumple(points$x, points$y, points$z, pixel_size)$rumple
  stopifnot(identical(score(), score_areas()), identical(score(), wrapper()))

  times <- rbind(construct_las = measure(construct_las), decimate = measure(decimate),
                 select = measure(select), copy_xyz = measure(copy_xyz),
                 triangulate = measure(triangulate), score_areas = measure(score_areas),
                 score = measure(score), wrapper = measure(wrapper))
  data.frame(density, pixel_size, points = length(points$z), selected = length(indices),
             stage = rownames(times), times, row.names = NULL)
}

grid <- expand.grid(density = c(5, 100), pixel_size = c(1, 0.25))
results <- do.call(rbind, Map(profile_case, grid$density, grid$pixel_size))
dir.create("benchmarks/results", recursive = TRUE, showWarnings = FALSE)
output <- tempfile("rumple-profile-", tmpdir = "benchmarks/results")
dir.create(output)
utils::write.csv(results, file.path(output, "profile.csv"), row.names = FALSE)
writeLines(c(
  paste("UTC:", format(Sys.time(), tz = "UTC", usetz = TRUE)),
  paste("Installed revision:", Sys.getenv("LIDRMETRICS_BENCH_REVISION", unset = "unspecified")),
  paste("CPU:", Sys.getenv("LIDRMETRICS_BENCH_CPU", unset = "unspecified")),
  "One lidR thread, one data.table thread. Synthetic 20 m plots, seed 8101.",
  "R allocations from bench::mark; all timed trials include garbage collection when it occurs.",
  capture.output(print(utils::sessionInfo()))
), file.path(output, "metadata.txt"))
print(results, row.names = FALSE, digits = 4)
message("Results: ", output)
