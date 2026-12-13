# Summarise tile-benchmark.R results: median times, speedups and raster parity.
#
# Usage: Rscript --vanilla benchmarks/tile-summary.R <results_dir> [baseline] [candidate]

args <- commandArgs(trailingOnly = TRUE)
dir <- args[[1L]]
base <- if (length(args) >= 2L) args[[2L]] else "legacy"
cand <- if (length(args) >= 3L) args[[3L]] else "cpp"

files <- list.files(dir, "__[^_]+\\.csv$", full.names = TRUE)
runs <- do.call(rbind, lapply(files, function(file) {
  run <- utils::read.csv(file)
  if (is.null(run$min_cell_points)) run$min_cell_points <- 0L
  run[c("label", "tile", "metric", "res", "min_cell_points", "points", "cells", "rep", "elapsed_s")]
}))
key <- c("label", "tile", "metric")
med <- stats::aggregate(elapsed_s ~ label + tile + metric + points + cells, runs, stats::median)
reps <- stats::aggregate(elapsed_s ~ label + tile + metric, runs, length)
names(reps)[4L] <- "reps"
med <- merge(med, reps, by = key)

wide <- merge(med[med$label == base, ], med[med$label == cand, ],
              by = c("tile", "metric", "points", "cells"), suffixes = c("_base", "_cand"), all = TRUE)

# Compare rasters layer by layer: names, missing cells and largest absolute difference.
parity <- function(tile, metric) {
  stem <- function(label) file.path(dir, paste(label, tile, metric, sep = "__"))
  if (!file.exists(paste0(stem(base), ".tif")) || !file.exists(paste0(stem(cand), ".tif"))) {
    return(c(names_equal = NA, na_mismatch = NA, max_abs_diff = NA, worst_layer = NA))
  }
  a <- terra::values(terra::rast(paste0(stem(base), ".tif")), mat = TRUE)
  b <- terra::values(terra::rast(paste0(stem(cand), ".tif")), mat = TRUE)
  na <- readRDS(paste0(stem(base), "-names.rds"))
  nb <- readRDS(paste0(stem(cand), "-names.rds"))
  if (!identical(na, nb) || !identical(dim(a), dim(b))) {
    return(c(names_equal = FALSE, na_mismatch = NA, max_abs_diff = NA, worst_layer = NA))
  }
  mismatch <- colSums(is.na(a) != is.na(b))
  diff <- abs(a - b)
  diff[is.na(diff)] <- 0
  layer <- apply(diff, 2L, max)
  c(names_equal = TRUE, na_mismatch = sum(mismatch),
    max_abs_diff = max(layer), worst_layer = na[[which.max(layer)]])
}
checks <- t(mapply(parity, wide$tile, wide$metric))
wide <- cbind(wide, as.data.frame(checks, stringsAsFactors = FALSE))
wide$speedup <- wide$elapsed_s_base / wide$elapsed_s_cand

null <- med[med$metric == "null" & med$label == cand, c("tile", "elapsed_s")]
names(null)[2L] <- "lidr_overhead_s"
wide <- merge(wide, null, by = "tile", all.x = TRUE)
wide$cand_minus_overhead_s <- wide$elapsed_s_cand - wide$lidr_overhead_s

out <- wide[order(wide$points, -wide$elapsed_s_base), c(
  "tile", "points", "cells", "metric", "reps_base", "elapsed_s_base", "reps_cand",
  "elapsed_s_cand", "speedup", "lidr_overhead_s", "cand_minus_overhead_s",
  "names_equal", "na_mismatch", "max_abs_diff", "worst_layer")]
utils::write.csv(out, file.path(dir, "summary.csv"), row.names = FALSE)
print(format(out, digits = 3), row.names = FALSE)
