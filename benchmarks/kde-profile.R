# Run from the repository root with the installed package on R_LIBS.
source("benchmarks/cases.R")

profile_kde <- function(density, zmin) {
  z <- benchmark_points(density, side = 20, seed = 8101L)$z
  retained <- if (is.na(zmin)) z else z[z > zmin]
  estimate <- function() stats::density(retained, bw = 2)
  curve <- estimate()
  scan <- function() which(diff(sign(diff(curve$y))) < 0) + 1L
  runs <- list(wrapper = function() lidRmetrics::metrics_kde(z, zmin = zmin),
               density = estimate, scan = scan)
  do.call(rbind, lapply(names(runs), function(stage) {
    run <- runs[[stage]]
    invisible(run())
    timing <- bench::mark(run(), iterations = 50L, check = FALSE,
                          filter_gc = FALSE, memory = capabilities("profmem"))
    elapsed <- as.numeric(timing$time[[1L]])
    data.frame(density, zmin, points = length(z), retained = length(retained), stage,
               repeats = length(elapsed), median_s = stats::median(elapsed),
               iqr_s = stats::IQR(elapsed), min_s = min(elapsed), max_s = max(elapsed),
               r_alloc_bytes = as.numeric(timing$mem_alloc))
  }))
}

grid <- expand.grid(density = c(5, 100), zmin = c(NA_real_, 2))
results <- do.call(rbind, Map(profile_kde, grid$density, grid$zmin))
dir.create("benchmarks/results", recursive = TRUE, showWarnings = FALSE)
output <- tempfile("kde-profile-", tmpdir = "benchmarks/results")
dir.create(output)
utils::write.csv(results, file.path(output, "profile.csv"), row.names = FALSE)
writeLines(c(
  paste("UTC:", format(Sys.time(), tz = "UTC", usetz = TRUE)),
  paste("Installed revision:", Sys.getenv("LIDRMETRICS_BENCH_REVISION", unset = "unspecified")),
  paste("CPU:", Sys.getenv("LIDRMETRICS_BENCH_CPU", unset = "unspecified")),
  "Synthetic 20 m plots, seed 8101, bandwidth 2 and default density grid.",
  "R allocations from bench::mark; timed trials include garbage collection when it occurs.",
  capture.output(print(utils::sessionInfo()))
), file.path(output, "metadata.txt"))
print(results, row.names = FALSE, digits = 4)
message("Results: ", output)
