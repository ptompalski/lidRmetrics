benchmark_points <- function(density, side, seed) {
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion")
  n <- as.integer(density * side^2)
  x <- round(stats::runif(n, 0.1, side - 0.1), 2)
  y <- round(stats::runif(n, 0.1, side - 0.1), 2)
  layer <- findInterval(stats::runif(n), c(0.2, 0.45, 0.7)) + 1L
  centers <- c(0, 4, 12, 23)[layer] + (layer > 1) * (2 * sin(x / 8) + y / side)
  z <- round(stats::rnorm(n, centers, c(0.3, 1, 2, 3)[layer]), 2)
  totals <- as.integer(findInterval(stats::runif(n), c(0.45, 0.85, 0.98)) + 1L)
  returns <- as.integer(floor(stats::runif(n) * totals) + 1)
  list(x = x, y = y, z = z, i = as.integer(20 + 4 * pmax(z, 0)),
       ReturnNumber = returns, NumberOfReturns = totals)
}

benchmark_case <- function(id, level, metric, dataset, n, density, params, run) {
  list(
    metadata = data.frame(
      case = id, level = level, metric = metric, dataset = dataset, points = n,
      density_pts_per_m2 = density,
      parameters = paste(vapply(names(params), function(name) {
        paste0(name, "=", paste(params[[name]], collapse = "/"))
      }, character(1)), collapse = ", "),
      stringsAsFactors = FALSE
    ),
    run = run
  )
}

vector_case <- function(metric, points, density, reference, params = list(), suffix = "") {
  force(metric)
  name <- paste0("metrics_", metric)
  args <- c(points[intersect(names(formals(reference[[name]])), names(points))], params)
  if ("pixel_size" %in% names(formals(reference[[name]])) && is.null(args$pixel_size)) {
    args$pixel_size <- params$pixel_size <- 1
  }
  defaults <- formals(reference[[name]])
  for (parameter in setdiff(intersect(c("zmin", "vox_size", "pixel_size", "dz", "bw"),
                                      names(defaults)), names(params))) {
    params[[parameter]] <- eval(defaults[[parameter]], envir = baseenv())
  }
  benchmark_case(paste0("vector-", metric, suffix), "vector", metric, "synthetic",
                 length(points$z), density, params,
                 function(implementation, is_reference) do.call(implementation[[name]], args))
}

pixel_case <- function(metric, las, res, dataset, density = NA_real_, suffix = "",
                       pixel_size = NULL, vox_size = NULL) {
  force(las)
  force(res)
  force(pixel_size)
  force(vox_size)
  shortcut <- paste0(".metrics_", metric)
  params <- list(pixel_res = res, zmin = NA, pixel_size = pixel_size)
  if (is.null(pixel_size)) params$pixel_size <- NULL
  if (!is.null(vox_size)) params$vox_size <- vox_size
  benchmark_case(paste0("pixel-", metric, suffix), "pixel", metric, dataset,
                 lidR::npoints(las), density, params,
                 function(implementation, is_reference) {
                   formula <- implementation[[shortcut]]
                   if (!is.null(pixel_size)) {
                     if (metric %in% c("rumple", "texture")) {
                       # These shortcuts already supply their fourth argument.
                       formula[[2L]][[5L]] <- pixel_size
                     } else {
                       formula[[2L]] <- as.call(c(as.list(formula[[2L]]), list(pixel_size = pixel_size)))
                     }
                   }
                   if (!is.null(vox_size)) {
                     formula[[2L]] <- as.call(c(as.list(formula[[2L]]), list(vox_size = vox_size)))
                   }
                   if (is_reference) formula <- legacy_formula(formula)
                   lidR::pixel_metrics(las, formula, res = res, pkg = "terra")
                 })
}

catalog_case <- function(points, directory, res, chunk_size, density, metric = "set2",
                         vox_size = NULL, suffix = "") {
  id <- paste0("catalog-", metric, suffix)
  tiles <- file.path(directory, id)
  dir.create(tiles)
  groups <- 1L + (points$x >= chunk_size) + 2L * (points$y >= chunk_size)
  for (tile in seq_len(4L)) {
    data <- lapply(points, function(values) values[groups == tile])
    las <- suppressMessages(metric_las(data))
    lidR::writeLAS(las, file.path(tiles, paste0("tile-", tile, ".laz")))
  }
  params <- list(pixel_res = res, chunk_size = chunk_size, requested_buffer = 0,
                 wall_to_wall = TRUE, zmin = NA, output = "GeoTIFF-FLT8S")
  if (!is.null(vox_size)) params$vox_size <- vox_size
  benchmark_case(id, "catalog", metric, "synthetic-4-laz", length(points$z), density, params,
                 function(implementation, is_reference) {
                   catalog <- suppressMessages(lidR::readLAScatalog(
                     tiles, progress = FALSE, chunk_size = chunk_size, chunk_buffer = 0
                   ))
                   lidR::opt_progress(catalog) <- FALSE
                   formula <- implementation[[paste0(".metrics_", metric)]]
                   if (!is.null(vox_size)) {
                     formula[[2L]] <- as.call(c(as.list(formula[[2L]]), list(vox_size = vox_size)))
                   }
                   if (is_reference) formula <- legacy_formula(formula)
                   result <- lidR::pixel_metrics(catalog, formula, res = res, pkg = "terra")
                   output <- file.path(directory, if (is_reference) "reference.tif" else "candidate.tif")
                   terra::writeRaster(result, output, datatype = "FLT8S", overwrite = TRUE)
                 })
}

make_cases <- function(mode, directory, reference, selected) {
  if (mode == "megaplot") {
    metrics <- c("basic", "percentiles", "percabove", "dispersion", "canopydensity",
                 "Lmoments", "echo", "echo2", "interval", "lad", "kde", "HOME",
                 "voxels", "rumple", "texture", "set1", "set2", "set3")
    if (!is.null(selected)) {
      metrics <- metrics[paste0("pixel-", metrics, "-megaplot") == selected]
      if (!length(metrics)) stop("Unknown Megaplot case: ", selected)
    }
    megaplot <- read_benchmark_megaplot()
    return(lapply(metrics, function(metric) {
      pixel_case(metric, megaplot, 20, "lidR-Megaplot.laz", suffix = "-megaplot")
    }))
  }

  density <- 5
  vector_points <- benchmark_points(density, side = 20, seed = 8101L)
  pixel_points <- benchmark_points(density, side = 40, seed = 8102L)
  las <- suppressMessages(metric_las(pixel_points))
  metrics <- c("basic", "HOME", "voxels", "set1", "set2", "set3")
  if (mode == "full") {
    metrics <- c(metrics, "percentiles", "percabove", "canopydensity", "dispersion", "echo",
                 "echo2", "interval", "lad", "Lmoments", "kde", "rumple", "texture")
  }
  cases <- lapply(metrics, vector_case, points = vector_points, density = density,
                  reference = reference)
  cases <- c(cases, list(
    pixel_case("set2", las, 20, "synthetic", density),
    pixel_case("set3", las, 20, "synthetic", density)
  ))
  if (is.null(selected) || identical(selected, "catalog-set2")) {
    catalog_points <- benchmark_points(density, side = 80, seed = 8103L)
    cases <- c(cases, list(catalog_case(catalog_points, directory, res = 20,
                                      chunk_size = 40, density = density)))
  }

  if (mode == "full") {
    large_metrics <- c("set1", "set2", "percentiles", "dispersion", "Lmoments",
                       "echo", "echo2", "interval", "lad", "kde", "texture")
    if (!is.null(selected)) {
      large_metrics <- large_metrics[paste0("vector-", large_metrics, "-density-100") == selected]
    }
    if (length(large_metrics)) {
      points <- benchmark_points(100, side = 20, seed = 8101L)
      cases <- c(cases, lapply(large_metrics, vector_case, points = points, density = 100,
                               reference = reference, suffix = "-density-100"))
    }
    if (is.null(selected) || identical(selected, "vector-dispersion-vci")) {
      cases <- c(cases, list(vector_case("dispersion", vector_points, density, reference,
                                        list(dz = 0.5, zmax = 30), "-vci")))
    }
    catalog_parameters <- list(
      "catalog-set3" = list(density = density, suffix = ""),
      "catalog-set3-voxel-0.5" = list(density = density, vox_size = 0.5, suffix = "-voxel-0.5"),
      "catalog-set3-density-25" = list(density = 25, suffix = "-density-25")
    )
    if (!is.null(selected)) {
      catalog_parameters <- catalog_parameters[intersect(selected, names(catalog_parameters))]
    }
    for (params in catalog_parameters) {
      points <- benchmark_points(params$density, side = 80, seed = 8103L)
      cases <- c(cases, list(do.call(catalog_case, c(list(points, directory, 20, 40),
                                                  params, list(metric = "set3")))))
    }
    if (is.null(selected) || identical(selected, "pixel-set3-density-25")) {
      dense_las <- suppressMessages(metric_las(benchmark_points(25, side = 40, seed = 8102L)))
      cases <- c(cases, list(pixel_case("set3", dense_las, 20, "synthetic", 25,
                                       "-density-25")))
    }
    if (is.null(selected) || grepl("^(vector-(rumple|set3)|pixel-rumple|pixel-set3-.*subcell)", selected)) {
      dense <- benchmark_points(100, side = 20, seed = 8101L)
      cases <- c(cases, list(
        vector_case("rumple", vector_points, density, reference, list(pixel_size = 0.25), "-subcell-0.25"),
        vector_case("rumple", dense, 100, reference, suffix = "-density-100"),
        vector_case("rumple", dense, 100, reference, list(pixel_size = 0.25), "-density-100-subcell-0.25"),
        vector_case("set3", vector_points, density, reference, list(pixel_size = 0.25), "-subcell-0.25"),
        vector_case("set3", dense, 100, reference, list(pixel_size = 0.25), "-density-100-subcell-0.25"),
        pixel_case("rumple", las, 20, "synthetic", density, pixel_size = 1),
        pixel_case("rumple", las, 20, "synthetic", density, "-subcell-0.25", 0.25),
        pixel_case("set3", las, 20, "synthetic", density, "-subcell-0.25", 0.25)
      ))
    }
    for (value in c(1, 10, 25, 50, 100)) {
      id <- paste0("-density-", value)
      if (is.null(selected) || identical(selected, paste0("vector-set3", id))) {
        points <- benchmark_points(value, side = 20, seed = 8101L)
        cases <- c(cases, list(vector_case("set3", points, value, reference, suffix = id)))
      }
    }
    for (value in c(0.25, 0.5, 2)) {
      cases <- c(cases, list(vector_case("voxels", vector_points, density, reference,
                                        list(vox_size = value), paste0("-voxel-", value))))
    }
    for (value in c(0.5, 2)) {
      suffix <- paste0("-voxel-", value)
      cases <- c(cases, list(
        vector_case("set3", vector_points, density, reference, list(vox_size = value), suffix),
        pixel_case("set3", las, 20, "synthetic", density, suffix, vox_size = value)
      ))
    }
    for (value in c(0, 2, 5)) {
      cases <- c(cases, list(vector_case("set3", vector_points, density, reference,
                                        list(zmin = value), paste0("-zmin-", value))))
    }
    for (value in c(10, 25, 30, 50)) {
      cases <- c(cases, list(pixel_case("set3", las, value, "synthetic", density,
                                       paste0("-res-", value))))
    }
    if (is.null(selected) || grepl("-megaplot($|-subcell-)", selected)) {
      megaplot <- read_benchmark_megaplot()
      cases <- c(cases, list(
        pixel_case("set1", megaplot, 20, "lidR-Megaplot.laz", suffix = "-megaplot"),
        pixel_case("set2", megaplot, 20, "lidR-Megaplot.laz", suffix = "-megaplot"),
        pixel_case("set3", megaplot, 20, "lidR-Megaplot.laz", suffix = "-megaplot"),
        pixel_case("rumple", megaplot, 20, "lidR-Megaplot.laz", suffix = "-megaplot", pixel_size = 1),
        pixel_case("rumple", megaplot, 20, "lidR-Megaplot.laz", suffix = "-megaplot-subcell-0.25", pixel_size = 0.25),
        pixel_case("texture", megaplot, 20, "lidR-Megaplot.laz", suffix = "-megaplot", pixel_size = 1),
        pixel_case("texture", megaplot, 20, "lidR-Megaplot.laz", suffix = "-megaplot-subcell-0.25", pixel_size = 0.25),
        pixel_case("set3", megaplot, 20, "lidR-Megaplot.laz", suffix = "-megaplot-subcell-0.25", pixel_size = 0.25)
      ))
    }
  }
  if (!is.null(selected)) {
    cases <- Filter(function(case) identical(case$metadata$case, selected), cases)
    if (!length(cases)) stop("Unknown benchmark case for ", mode, " mode: ", selected)
  }
  cases
}

read_benchmark_megaplot <- function() {
  path <- system.file("extdata", "Megaplot.laz", package = "lidR", mustWork = TRUE)
  lidR::readLAS(path)
}
