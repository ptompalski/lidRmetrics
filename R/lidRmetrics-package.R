#' @useDynLib lidRmetrics, .registration = TRUE
#' @importFrom Rcpp evalCpp
#' @details The metric functions accept point attributes as vectors. Pass
#'   a formula to lidR to apply the same metrics to clouds, plots or pixels.
#' @references Use \code{citation("lidRmetrics")} for the package citation.
#'   Individual help pages identify method and implementation sources.
#' @examples
#' metrics_basic(c(0, 1, 4, 5))
"_PACKAGE"

# Columns resolved in data.table and dplyr expressions in the legacy paths.
utils::globalVariables(c("X", "Y", "Z", "Zmax", "int_csum1", "int_csum2",
                         "n", "perc", "zmax"))
