# Run from the repository root with covr and a GCC/gcov toolchain on PATH.
Sys.setenv(TZ = "UTC", RGL_USE_NULL = "true")

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) <= 1L, file.exists("DESCRIPTION"))
output <- if (length(args)) args[1L] else "benchmarks/results/coverage"
dir.create(output, recursive = TRUE, showWarnings = FALSE)

coverage <- covr::package_coverage(quiet = FALSE, line_exclusions = NULL,
                                   function_exclusions = NULL)
lines <- covr::tally_coverage(coverage, by = "line")
lines <- lines[grepl("^(R|src)/", lines$filename), , drop = FALSE]
lines$language <- ifelse(startsWith(lines$filename, "R/"), "R", "C++")
stopifnot(all(c("R", "C++") %in% lines$language))

# Some reports store GCC counts as signed 32-bit integers. A negative count
# from the long-vector run still records execution.
counts <- data.frame(covered = as.integer(lines$value != 0), total = rep.int(1L, nrow(lines)))
by_file <- aggregate(counts, list(language = lines$language, file = lines$filename), sum)
by_language <- aggregate(counts, list(language = lines$language), sum)
by_language$percentage <- 100 * by_language$covered / by_language$total

write.csv(lines, file.path(output, "lines.csv"), row.names = FALSE)
write.csv(by_file, file.path(output, "files.csv"), row.names = FALSE)
write.csv(by_language, file.path(output, "languages.csv"), row.names = FALSE)
packages <- c("covr", "Rcpp", "testthat", "lidR", "Lmoments", "ForestTools", "GLCMTextures")
versions <- vapply(packages, function(pkg) as.character(packageVersion(pkg)), character(1))
writeLines(c(paste(names(versions), versions), "", capture.output(sessionInfo())),
           file.path(output, "session.txt"))
print(by_language, row.names = FALSE)
uncovered <- lines[lines$value == 0, c("filename", "line")]
if (nrow(uncovered)) {
  print(uncovered, row.names = FALSE)
  quit(status = 1L)
}
