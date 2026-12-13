# Run from the repository root with Phase 5A installed.
source("benchmarks/cases.R")
source("tests/testthat/helper-reference.R")

lidR::set_lidr_threads(1L)
data.table::setDTthreads(1L)
triangle_info <- utils::getFromNamespace("C_tinfo", "lidR")
select_points <- utils::getFromNamespace("rumple_indices_cpp", "lidRmetrics")
triangulate <- function(xyz) suppressMessages(geometry::delaunayn(xyz[, 1:2], options = "QbB"))

reference_areas <- function(triangles, xyz) {
  areas <- triangle_info(triangles, xyz)
  sum(areas[, 5L]) / sum(areas[, 6L])
}

# Keep the benchmark wrapper and triangulation identical for both area routines.
benchmark_rumple <- function(x, y, z, pixel_size, area) {
  selected <- select_points(x, y, z, pixel_size)
  if (is.null(selected)) return(lidRmetrics::metrics_rumple(x, y, z, pixel_size))
  if (length(selected) <= 3L) return(list(rumple = NA_real_))
  xyz <- cbind(x[selected], y[selected], z[selected])
  value <- tryCatch(area(triangulate(xyz), xyz), error = function(e) {
    message(paste0(e, "\n'rumple_index' returned NA."))
    if (isTRUE(getOption("lidR.debug"))) dput(xyz[, 1:2])
    NA_real_
  })
  list(rumple = value)
}

check_areas <- function(area) {
  triangle <- matrix(1:3, nrow = 1)
  # The first triangle has 3D area sqrt(2)/2 and XY area 1/2. The second is flat
  # with area 2. The combined score is weighted by projected area.
  xyz <- rbind(c(0, 0, 0), c(1, 0, 0), c(0, 1, 1),
               c(3, 0, 0), c(5, 0, 0), c(3, 2, 0))
  stopifnot(isTRUE(all.equal(area(triangle, xyz), sqrt(2), tolerance = 1e-15)),
            isTRUE(all.equal(area(rbind(1:3, 4:6), xyz), (sqrt(2) + 4) / 5,
                             tolerance = 1e-15)),
            is.nan(area(matrix(integer(), ncol = 3), xyz)),
            is.nan(area(triangle, cbind(0:2, 0, 0))),
            identical(area(triangle, rbind(c(0, 0, 0), c(1, 0, 0), c(1, 0, 1))), Inf))
}

measure_pair <- function(level, points, pixel_size, paths, repeats, max_abs_diff) {
  # Alternate order across two blocks. Each block includes its own warmup.
  blocks <- lapply(c("lidR", "prototype", "prototype", "lidR"), function(name) {
    run <- paths[[name]]
    invisible(run())
    mark <- bench::mark(run(), iterations = repeats, check = FALSE,
                        filter_gc = FALSE, memory = capabilities("profmem"))
    seconds <- as.numeric(mark$time[[1L]])
    stopifnot(length(seconds) == repeats)
    list(name = name, seconds = seconds, bytes = as.numeric(mark$mem_alloc))
  })
  do.call(rbind, lapply(names(paths), function(name) {
    trials <- Filter(function(block) block$name == name, blocks)
    seconds <- unlist(lapply(trials, "[[", "seconds"))
    bytes <- vapply(trials, "[[", numeric(1), "bytes")
    data.frame(level, points, pixel_size, implementation = name,
               repeats = length(seconds), median_s = stats::median(seconds),
               iqr_s = stats::IQR(seconds), min_s = min(seconds), max_s = max(seconds),
               r_alloc_bytes = stats::median(bytes), max_abs_diff)
  }))
}

check_areas(reference_areas)
dir.create("benchmarks/results", recursive = TRUE, showWarnings = FALSE)
output <- tempfile("rumple-area-", tmpdir = "benchmarks/results")
dir.create(output)
prototype <- new.env()
source_file <- file.path(output, "rumple-area.cpp")
stopifnot(file.copy("benchmarks/rumple-area.cpp", source_file))
Rcpp::sourceCpp(source_file, env = prototype, cacheDir = output)
native_areas <- prototype$rumple_area_ratio
check_areas(native_areas)
bad_index <- tryCatch(native_areas(matrix(c(1L, 2L, 4L), nrow = 1),
                                      matrix(0, nrow = 3, ncol = 3)), error = conditionMessage)
stopifnot(identical(bad_index, "Triangle vertex index lies outside the coordinate matrix."))

compare_area <- function(triangles, xyz) {
  expected <- reference_areas(triangles, xyz)
  actual <- native_areas(triangles, xyz)
  if (!is.finite(expected)) {
    stopifnot(identical(actual, expected))
    return(0)
  }
  error <- abs(actual - expected)
  stopifnot(is.finite(actual), error <= 1e-12 * max(1, abs(expected)))
  error
}

# Both possible diagonals of a cocircular, non-planar square and a skinny facet.
square <- rbind(c(0, 0, 0), c(1, 0, 0), c(1, 1, 2), c(0, 1, 0))
fixed_diff <- max(compare_area(rbind(c(1L, 2L, 3L), c(1L, 3L, 4L)), square),
                  compare_area(rbind(c(1L, 2L, 4L), c(2L, 3L, 4L)), square),
                  compare_area(matrix(1:3, nrow = 1),
                               rbind(c(0, 0, 0), c(2, 2, 3), c(3, 3 + 1e-12, 4))))
set.seed(10831L)
seeded <- vapply(seq_len(200L), function(i) {
  offset <- if (i %% 2L) 0 else 6100000
  xyz <- cbind(stats::runif(50L) + offset, stats::runif(50L) - offset, stats::rnorm(50L))
  mesh <- without_warnings(triangulate(xyz))
  c(error = compare_area(mesh$value, xyz), warnings = length(mesh$warnings))
}, numeric(2))

collinear <- without_warnings(suppressMessages({
  benchmark_rumple(as.double(0:4), rep(0, 5), c(1, 2, 4, 3, 2), 1, native_areas)
}))
stopifnot(identical(collinear$value, list(rumple = NA_real_)), !length(collinear$warnings))

results <- list()
for (density in c(5, 100)) {
  points <- benchmark_points(density, side = 20, seed = 8101L)
  x <- points$x
  y <- points$y
  z <- points$z
  for (pixel_size in c(1, 0.25)) {
    idx <- select_points(x, y, z, pixel_size)
    xyz <- cbind(x[idx], y[idx], z[idx])
    triangles <- triangulate(xyz)
    difference <- compare_area(triangles, xyz)
    areas <- list(lidR = function() reference_areas(triangles, xyz),
                  prototype = function() native_areas(triangles, xyz))
    wrappers <- list(lidR = function() benchmark_rumple(x, y, z, pixel_size, reference_areas),
                     prototype = function() benchmark_rumple(x, y, z, pixel_size, native_areas))
    stopifnot(identical(wrappers$lidR(), lidRmetrics::metrics_rumple(x, y, z, pixel_size)))
    error <- abs(wrappers$prototype()$rumple - wrappers$lidR()$rumple)
    stopifnot(is.finite(error), error <= 1e-12)
    results[[length(results) + 1L]] <- rbind(
      measure_pair("areas", length(z), pixel_size, areas, 15L, difference),
      measure_pair("vector", length(z), pixel_size, wrappers, 10L, error)
    )
  }
}

las_path <- system.file("extdata", "Megaplot.laz", package = "lidR", mustWork = TRUE)
las <- lidR::readLAS(las_path, select = "xyz")
pixel_metrics <- function(formula) lidR::pixel_metrics(las, formula, res = 20, pkg = "terra")
benchmark_raster <- function(pixel_size, area) {
  previous <- options(lidRmetrics.benchmark_area = area)
  on.exit(options(previous))
  pixel_metrics(stats::as.formula(bquote(~benchmark_rumple(
    X, Y, Z, .(pixel_size), getOption("lidRmetrics.benchmark_area")
  ))))
}

for (pixel_size in c(1, 0.25)) {
  paths <- list(lidR = function() benchmark_raster(pixel_size, reference_areas),
                prototype = function() benchmark_raster(pixel_size, native_areas))
  exported <- stats::as.formula(bquote(~lidRmetrics::metrics_rumple(X, Y, Z, .(pixel_size))))
  public <- without_warnings(raster_metrics(pixel_metrics(exported)))
  expected <- without_warnings(raster_metrics(paths$lidR()))
  actual <- without_warnings(raster_metrics(paths$prototype()))
  difference <- metric_differences(actual$value, expected$value)
  stopifnot(identical(expected, public), identical(actual$warnings, expected$warnings),
            !length(difference$failures), difference$max_abs <= 1e-12)
  results[[length(results) + 1L]] <- measure_pair(
    "Megaplot", lidR::npoints(las), pixel_size, paths, 5L, difference$max_abs
  )
}

summary <- do.call(rbind, results)
utils::write.csv(summary, file.path(output, "summary.csv"), row.names = FALSE)
writeLines(c(
  paste("UTC:", format(Sys.time(), tz = "UTC", usetz = TRUE)),
  paste("Phase 5A baseline:", Sys.getenv("LIDRMETRICS_BENCH_REVISION", unset = "26b4711")),
  paste("CPU:", Sys.getenv("LIDRMETRICS_BENCH_CPU", unset = "unspecified")),
  "One lidR thread and one data.table thread; 20 m plots and raster pixels.",
  "Synthetic workload seed 8101; 200 parity meshes from seed 10831.",
  paste("Max absolute difference from direct mesh checks:", format(max(fixed_diff, seeded["error", ]))),
  paste("Seeded meshes with Qhull warnings:", sum(seeded["warnings", ] > 0)),
  "R allocation from bench::mark; native allocations are outside its measurement.",
  capture.output(print(utils::sessionInfo()))
), file.path(output, "metadata.txt"))
print(summary, row.names = FALSE, digits = 5)
message("Results: ", output)
