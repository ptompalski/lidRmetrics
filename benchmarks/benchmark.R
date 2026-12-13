# Run from the repository root using an installed candidate package.
source("tests/testthat/helper-reference.R")
source("tests/testthat/helper-points.R")
source("benchmarks/cases.R")

peak_rss <- function() {
  if (.Platform$OS.type == "windows" && requireNamespace("ps", quietly = TRUE)) {
    return(c(bytes = unname(ps::ps_memory_info()[["peak_wset"]]),
             method = "Windows PeakWorkingSetSize via ps"))
  }
  if (file.exists("/proc/self/status")) {
    field <- grep("^VmHWM:", readLines("/proc/self/status"), value = TRUE)
    if (length(field)) {
      kib <- as.numeric(strsplit(trimws(sub("^VmHWM:", "", field)), "[[:space:]]+")[[1L]][1L])
      return(c(bytes = 1024 * kib, method = "Linux /proc/self/status VmHWM"))
    }
  }
  c(bytes = NA, method = "Unavailable in R; use an OS peak-RSS wrapper")
}

benchmark_one <- function(case, candidate, reference, repeats) {
  id <- case$metadata$case
  message(id)
  compare <- function(implementation, is_reference) {
    without_warnings({
      result <- case$run(implementation, is_reference)
      if (case$metadata$level != "vector") result <- raster_metrics(result)
      result
    })
  }
  expected <- compare(reference, TRUE)
  actual <- compare(candidate, FALSE)
  if (case$metadata$metric == "texture" && !length(expected$value)) {
    stop("Texture reference returned no metrics in ", id)
  }
  differences <- metric_differences(actual$value, expected$value)
  if (length(differences$failures) || !identical(actual$warnings, expected$warnings)) {
    stop("Parity failed in ", id, ": ",
         paste(c(differences$failures, if (!identical(actual$warnings, expected$warnings)) {
           paste0("reference warnings: [", paste(expected$warnings, collapse = " | "),
                  "]; candidate warnings: [", paste(actual$warnings, collapse = " | "), "]")
         }), collapse = "; "))
  }

  # Preflight runs both implementations once before the timed candidate trials.
  result <- without_warnings(bench::mark(
    case$run(candidate, FALSE), iterations = repeats, check = FALSE,
    filter_gc = FALSE, memory = capabilities("profmem")
  ))$value
  seconds <- as.numeric(result$time[[1L]])
  if (length(seconds) != repeats) stop("Unexpected number of timed trials in ", id)
  list(
    summary = cbind(case$metadata, data.frame(
      repeats = length(seconds), median_s = stats::median(seconds),
      iqr_s = stats::IQR(seconds), min_s = min(seconds), max_s = max(seconds),
      r_alloc_bytes = as.numeric(result$mem_alloc), gc_count = result$n_gc,
      parity = "pass", max_abs_diff = differences$max_abs, max_rel_diff = differences$max_rel,
      preflight_warnings = paste(actual$warnings, collapse = " | ")
    )),
    trials = data.frame(case = id, trial = seq_along(seconds), elapsed_s = seconds)
  )
}

main <- function(args) {
  if (!length(args)) args <- "smoke"
  peak_only <- length(args) == 3L && identical(args[3L], "--peak-only")
  if ((length(args) > 2L && !peak_only) || !args[1L] %in% c("smoke", "full", "megaplot")) {
    stop("Usage: Rscript benchmarks/benchmark.R [smoke|full|megaplot] [case] [--peak-only]")
  }
  mode <- args[1L]
  selected <- if (length(args) >= 2L) args[2L]
  repeats <- switch(mode, smoke = 3L, full = 5L, megaplot = 7L)
  required <- c("lidRmetrics", "lidR", "bench", "geometry", "Lmoments", "terra", "future")
  if (mode != "smoke") required <- c(required, "ForestTools")
  missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) stop("Install benchmark requirements: ", paste(missing, collapse = ", "))

  # Several baseline metrics expect lidR on the search path. Catalog chunks
  # run sequentially and the same single-thread settings apply to both paths.
  suppressPackageStartupMessages(library(lidR))
  suppressPackageStartupMessages(library(lidRmetrics))
  suppressPackageStartupMessages(library(future))
  future::plan(future::sequential)
  lidR::set_lidr_threads(1L)
  data.table::setDTthreads(1L)
  options(lidR.raster.default = "terra")

  echo2_labels <- match.arg(Sys.getenv("LIDRMETRICS_BENCH_ECHO2", unset = "return-number"),
                            c("return-number", "legacy"))
  reference <- legacy_metrics("tests/testthat/fixtures/legacy/R",
                              correct_echo2 = echo2_labels == "return-number")
  options(lidRmetrics.legacy = reference)
  candidate <- asNamespace("lidRmetrics")
  root <- "benchmarks/results"
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  output <- tempfile(paste0(if (peak_only) "peak-" else "", mode, "-"), tmpdir = root)
  dir.create(output)
  work <- tempfile("lidRmetrics-benchmark-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)

  cases <- make_cases(mode, work, reference, selected)
  if (peak_only) {
    message("Measuring candidate-only process peak for ", selected)
    invisible(cases[[1L]]$run(candidate, FALSE))
    utils::write.csv(cases[[1L]]$metadata, file.path(output, "case.csv"), row.names = FALSE)
  } else {
    results <- lapply(cases, benchmark_one, candidate = candidate, reference = reference, repeats = repeats)
    utils::write.csv(do.call(rbind, lapply(results, "[[", "summary")),
                     file.path(output, "summary.csv"), row.names = FALSE)
    utils::write.csv(do.call(rbind, lapply(results, "[[", "trials")),
                     file.path(output, "trials.csv"), row.names = FALSE)
  }
  peak <- peak_rss()
  compiler <- Sys.which(c("cc", "c++", "make", "gcc", "g++"))
  revision <- Sys.getenv("LIDRMETRICS_BENCH_REVISION", unset = "unspecified")
  cpu <- Sys.getenv("LIDRMETRICS_BENCH_CPU", unset = Sys.getenv("PROCESSOR_IDENTIFIER", unset = "unspecified"))
  writeLines(c(
    paste("UTC:", format(Sys.time(), tz = "UTC", usetz = TRUE)),
    paste("Pinned reference commit:", legacy_commit),
    paste("Reference echo2 labels:", echo2_labels),
    paste("Candidate source revision (supplied by caller):", revision),
    paste("Installed candidate version:", utils::packageVersion("lidRmetrics")),
    paste("Machine:", paste(Sys.info()[c("sysname", "release", "version", "machine")], collapse = " ")),
    paste("CPU:", cpu),
    paste("Logical cores:", parallel::detectCores(), "Physical cores:", parallel::detectCores(logical = FALSE)),
    paste("lidR threads:", lidR::get_lidr_threads(), "data.table threads:", data.table::getDTthreads(),
          "future plan: sequential"),
    paste("Compiler tools on PATH:", paste(names(compiler), compiler, sep = "=", collapse = ", ")),
    paste("Mode:", mode, "Repeats:", if (peak_only) 1L else repeats,
          "Case filter:", if (is.null(selected)) "all" else selected),
    "Synthetic seeds: 8101 (20 m vector), 8102 (40 m pixel), 8103 (80 m catalog)",
    "Numerics: exact schema/count/special values; finite tolerance is 1e-10 + 1e-8 * abs(reference)",
    if (peak_only) {
      "R allocations: profiling disabled for the peak-only run."
    } else {
      "R allocations: bench::mark mem_alloc (one profiled invocation; excludes native allocations)."
    },
    paste("Process peak RSS bytes:", peak[["bytes"]], "Method:", peak[["method"]]),
    if (peak_only) {
      "Process peak covers setup, loaded libraries and one candidate call; no parity preflight was run."
    } else {
      "Process peak covers setup, loaded libraries, the reference, and all selected cases."
    },
    "",
    capture.output(print(utils::sessionInfo()))
  ), file.path(output, "metadata.txt"))
  message("Results: ", output)
}

main(commandArgs(trailingOnly = TRUE))
