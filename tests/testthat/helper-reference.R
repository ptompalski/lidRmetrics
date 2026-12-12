legacy_commit <- "aa9f66f957f99b4e938ff874e52936d79e6f3452"

# Independent expected counts for numeric LAS returns in tests and benchmarks.
reference_echo2 <- function(ReturnNumber, KeepReturns = c(1, 2, 3, 4), z = NULL, zmin = NA) {
  if (!is.na(zmin)) ReturnNumber <- ReturnNumber[z > zmin]
  labels <- if (is.null(KeepReturns)) sort(unique(ReturnNumber)) else sort(KeepReturns)
  counts <- lapply(labels, function(label) {
    n <- sum(ReturnNumber == label, na.rm = TRUE)
    if (n) n else NA_integer_
  })
  stats::setNames(counts, paste0("n_return_", labels))
}

legacy_metrics <- function(path, correct_echo2 = FALSE) {
  bindings <- new.env(parent = baseenv())
  bindings$hist <- graphics::hist
  bindings$IQR <- stats::IQR
  bindings$median <- stats::median
  bindings$sd <- stats::sd
  bindings[["%>%"]] <- magrittr::`%>%`
  delayedAssign("LAS", lidR::LAS, assign.env = bindings)
  delayedAssign("entropy", lidR::entropy, assign.env = bindings)
  delayedAssign("VCI", lidR::VCI, assign.env = bindings)

  legacy <- new.env(parent = bindings)
  bindings[[":::"]] <- function(package, name) {
    package <- as.character(substitute(package))
    name <- as.character(substitute(name))
    if (identical(package, "lidRmetrics")) {
      get(name, envir = legacy, inherits = FALSE)
    } else {
      utils::getFromNamespace(name, package)
    }
  }

  sources <- list.files(path, pattern = "\\.R$", full.names = TRUE)
  if (!length(sources)) stop("No legacy sources found at ", path)
  for (source in sources) sys.source(source, envir = legacy)
  if (correct_echo2) legacy$metrics_echo2 <- reference_echo2
  lockEnvironment(bindings, bindings = TRUE)
  lockEnvironment(legacy, bindings = TRUE)
  legacy
}

legacy_formula <- function(shortcut) {
  # lidR deparses formulas before evaluating each cell, dropping their environments.
  call <- shortcut[[2L]]
  call[[1L]] <- as.call(list(as.name("$"), quote(getOption("lidRmetrics.legacy")), call[[1L]]))
  shortcut[[2L]] <- call
  shortcut
}

without_warnings <- function(expr) {
  warnings <- character()
  value <- withCallingHandlers(expr, warning = function(warning) {
    warnings <<- c(warnings, conditionMessage(warning))
    invokeRestart("muffleWarning")
  })
  list(value = value, warnings = warnings)
}

# Hold the schema and special values exact. Each finite, non-count number
# may differ by an absolute floor plus a relative tolerance at its scale.
metric_differences <- function(actual, expected) {
  failures <- character()
  max_abs <- max_rel <- 0
  visit <- function(actual, expected, path, field) {
    if (!identical(typeof(actual), typeof(expected)) ||
        !identical(length(actual), length(expected)) ||
        !identical(attributes(actual), attributes(expected))) {
      failures <<- c(failures, paste(path, "type, length or attributes differ"))
      return(invisible(NULL))
    }
    if (typeof(expected) == "list") {
      for (index in seq_along(expected)) {
        field_name <- if (is.null(names(expected))) "" else names(expected)[[index]]
        child <- paste0(path, "[", index, "]", if (nzchar(field_name)) paste0(" ", field_name))
        visit(actual[[index]], expected[[index]], child, field_name)
      }
    } else if (!is.double(expected) ||
               grepl("^(n($|_)|vn$|kde_peaks_count$|extent$|resolution$)", field)) {
      if (!identical(actual, expected)) {
        failures <<- c(failures, paste(path, "exact values differ"))
      }
    } else {
      finite <- is.finite(expected)
      if (!identical(finite, is.finite(actual)) ||
          !identical(actual[!finite], expected[!finite])) {
        failures <<- c(failures, paste(path, "NA, NaN or signed infinity differ"))
        return(invisible(NULL))
      }
      if (any(finite)) {
        absolute <- abs(actual[finite] - expected[finite])
        scale <- abs(expected[finite])
        max_abs <<- max(max_abs, absolute)
        if (any(scale > 0)) {
          max_rel <<- max(max_rel, absolute[scale > 0] / scale[scale > 0])
        }
        if (any(absolute > 1e-10 + 1e-8 * scale)) {
          failures <<- c(failures, paste(path, "numeric tolerance exceeded"))
        }
      }
    }
    invisible(NULL)
  }
  visit(actual, expected, "result", "")
  list(failures = failures, max_abs = max_abs, max_rel = max_rel)
}

raster_metrics <- function(raster) {
  if (!inherits(raster, "SpatRaster")) stop("Expected a terra SpatRaster")
  layers <- terra::values(raster, mat = TRUE)
  bands <- lapply(seq_len(ncol(layers)), function(index) layers[, index])
  names(bands) <- colnames(layers)
  list(
    geometry = list(
      extent = as.vector(terra::ext(raster)),
      resolution = terra::res(raster),
      shape = dim(raster),
      crs = terra::crs(raster)
    ),
    bands = bands
  )
}
