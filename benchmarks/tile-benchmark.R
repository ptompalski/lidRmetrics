# Time lidR::pixel_metrics() for one lidRmetrics shortcut on a real ALS tile.
#
# Usage:
#   Rscript --vanilla benchmarks/tile-benchmark.R <package_lib> <label> <tile> \
#     <metric> <reps> <out_dir> [res] [profile]
#
# <metric> is a shortcut suffix such as set3, or "null" for lidR overhead only.
#
# <package_lib> holds the lidRmetrics build to time. Dependencies are taken
# from R_LIBS. Reading and decompressing the tile is not timed. Each repetition
# runs the same formula shortcut used by users, e.g. .metrics_set3, with one
# lidR and one data.table thread. With profile = "profile", one extra run is
# recorded with Rprof() and summarised by function.

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) >= 6L)
package_lib <- normalizePath(args[[1L]])
label <- args[[2L]]
tile <- args[[3L]]
metric <- args[[4L]]
reps <- as.integer(args[[5L]])
out_dir <- args[[6L]]
res <- if (length(args) >= 7L) as.numeric(args[[7L]]) else 20
profile <- length(args) >= 8L && identical(args[[8L]], "profile")

.libPaths(c(package_lib, .libPaths()))
suppressPackageStartupMessages({
  library(lidR)
  library(lidRmetrics)
})
lidR::set_lidr_threads(1L)
data.table::setDTthreads(1L)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

tile_id <- sub("\\..*$", "", basename(tile))
las <- lidR::readLAS(tile, select = "xyzirnc", filter = "-drop_class 7 18 -drop_withheld")
stopifnot(!lidR::is.empty(las))
# Optionally drop sparse output cells, identically for every build. Texture's
# default gap filling errors on cells whose points have a degenerate XY hull.
min_cell_points <- as.integer(Sys.getenv("LIDRMETRICS_TILE_MIN_CELL_POINTS", "0"))
if (min_cell_points > 0L) {
  cell <- paste(floor(las$X / res), floor(las$Y / res))
  counts <- table(cell)
  las <- lidR::filter_poi(las, as.vector(counts[cell]) >= min_cell_points)
}
# "null" measures the lidR grouping and raster overhead that no metric can avoid.
formula <- if (metric == "null") ~list(n = length(Z)) else
  get(paste0(".metrics_", metric), envir = asNamespace("lidRmetrics"))

run <- function() lidR::pixel_metrics(las, formula, res = res, pkg = "terra")

times <- numeric(reps)
result <- NULL
for (r in seq_len(reps)) {
  gc(FALSE)
  started <- proc.time()[["elapsed"]]
  result <- suppressWarnings(run())
  times[[r]] <- proc.time()[["elapsed"]] - started
}

stem <- file.path(out_dir, paste(label, tile_id, metric, sep = "__"))
terra::writeRaster(result, paste0(stem, ".tif"), overwrite = TRUE,
                   datatype = "FLT8S", names = names(result))
saveRDS(names(result), paste0(stem, "-names.rds"))

if (profile) {
  prof_file <- paste0(stem, ".Rprof")
  gc(FALSE)
  utils::Rprof(prof_file, interval = 0.005, line.profiling = FALSE)
  invisible(suppressWarnings(run()))
  utils::Rprof(NULL)
  summary <- utils::summaryRprof(prof_file)
  total <- summary$by.total
  total$fun <- rownames(total)
  self <- summary$by.self
  self$fun <- rownames(self)
  utils::write.csv(total, paste0(stem, "-prof-total.csv"), row.names = FALSE)
  utils::write.csv(self, paste0(stem, "-prof-self.csv"), row.names = FALSE)
}

utils::write.csv(data.frame(
  label = label, tile = tile_id, metric = metric, res = res,
  min_cell_points = min_cell_points,
  points = lidR::npoints(las), cells = sum(!is.na(terra::values(result[[1L]]))),
  rep = seq_len(reps), elapsed_s = times,
  version = as.character(utils::packageVersion("lidRmetrics")),
  lidR = as.character(utils::packageVersion("lidR")),
  R = paste(R.version$major, R.version$minor, sep = "."),
  stringsAsFactors = FALSE
), paste0(stem, ".csv"), row.names = FALSE)
cat(sprintf("%s %s %s median %.3f s\n", label, tile_id, metric, stats::median(times)))
