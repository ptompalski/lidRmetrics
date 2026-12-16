#' Voxel occupancy and vertical structure
#'
#' Round a point cloud to a regular three-dimensional grid and summarize
#' occupancy, the height distribution of occupied cells and canopy volume classes.
#'
#' @inheritParams metrics_rumple
#' @param vox_size Voxel side length in the coordinate units. The default is 1.
#' @param zmin Optional cutoff in metres, applied strictly to rounded voxel
#'   heights. The default, \code{NA}, keeps all voxels.
#' @param enl Logical. Set to \code{TRUE} to include the effective number of
#'   layers. Each horizontal row of voxels forms one layer of thickness
#'   \code{vox_size}. The default is \code{FALSE}.
#' @seealso Use \code{.metrics_voxels} as a lidR formula with default arguments with 1-unit voxels.
#' @return A named list with the occupied voxel count (\code{vn}), percentage
#'   of occupied voxels in the bounding grid (\code{vFRall}) and percentage
#'   within occupied columns up to each column's top (\code{vFRcanopy}).
#'   Vertical histogram metrics are \code{vzsd}, \code{vzcv} and \code{vzrumple}.
#'   Canopy classes are percentages named \code{OpenGapSpace},
#'   \code{ClosedGapSpace}, \code{Euphotic} and \code{Oligophotic}.
#'   When \code{enl = TRUE}, \code{ENL2} is appended. An empty selection
#'   returns \code{NULL} by default and a named list of missing values
#'   when \code{enl = TRUE}. Absent canopy classes have
#'   \code{NA} percentages. Undefined histogram summaries can be non-finite.
#' @details Open and closed gaps are empty voxels above and below the highest
#'   occupied voxel within a column. Occupied voxels at or above 0.65 times
#'   their column's top elevation are euphotic and the rest are oligophotic.
#'   The histogram bins occupied heights at the voxel spacing and scales the
#'   counts to 0–1. \code{vzsd} is their sample standard deviation and
#'   \code{vzcv} is their coefficient of variation in percent.
#'   \code{vzrumple} uses the Euclidean distance between the scaled histogram
#'   frequencies and their lower bin edges, divided by the histogram height.
#'   \code{ENL2} is the inverse Simpson effective number of layers,
#'   \eqn{1 / \sum_i p_i^2}{1 / sum(p_i^2)}, where \eqn{p_i} is the share of retained voxels
#'   in layer \eqn{i}. Each occupied voxel contributes once to the layer
#'   at its rounded height. This is an adaptation of the terrestrial
#'   laser scanning metric to the voxel grid used by this function.
#' @references Lefsky, M. A., Cohen, W. B., Acker, S. A., Parker, G. G.,
#'   Spies, T. A. and Harding, D. (1999). Lidar remote sensing of the canopy
#'   structure and biophysical properties of Douglas-fir western hemlock forests.
#'   Remote Sensing of Environment, 70, 339–361.
#'   \doi{10.1016/S0034-4257(99)00052-8}.
#'   Ehbrecht, M., Schall, P., Juchheim, J., Ammer, C. and Seidel, D. (2016).
#'   Effective number of layers: A new measure for quantifying three-dimensional
#'   stand structure based on sampling with terrestrial LiDAR.
#'   Forest Ecology and Management, 380, 212–223.
#'   \doi{10.1016/j.foreco.2016.09.003}.
#' @export
#' @examples
#' metrics_voxels(c(0, 0, 0, 1), c(0, 0, 0, 1), c(0, 1, 3, 1))
#' metrics_voxels(c(0, 0, 0, 1), c(0, 0, 0, 1), c(0, 1, 3, 1), enl = TRUE)

metrics_voxels <- function(x, y, z, vox_size=1, zmin = NA, enl = FALSE) {
  assert_is_a_number(vox_size)
  if(!is.na(zmin))  assert_is_a_number(zmin)
  if (!is.vector(enl, "logical") || length(enl) != 1L || is.na(enl)) {
    stop("enl must be TRUE or FALSE.", call. = FALSE)
  }

  out <- FALSE
  if (is.vector(x, "numeric") && is.vector(y, "numeric") && is.vector(z, "numeric") &&
      length(x) == length(z) && length(y) == length(z) &&
      is.vector(vox_size) && length(vox_size) == 1L && is.finite(vox_size) && vox_size > 0 &&
      is.vector(zmin) && (is.na(zmin) || is.finite(zmin)) &&
      data.table::getNumericRounding() == 0L) {
    # The native kernel applies lidR:::round_any() and seq() rules to the voxel grid.
    out <- voxels_cpp(x, y, z, vox_size, if (is.na(zmin)) NA_real_ else zmin,
                      voxel_histogram, enl = enl)
  }
  if (identical(out, FALSE)) out <- metrics_voxels_legacy(x, y, z, vox_size, zmin, enl)
  if (is.null(out) && enl) {
    return(list(vn = NA_integer_, vFRall = NA_real_, vFRcanopy = NA_real_,
                vzrumple = NA_real_, vzsd = NA_real_, vzcv = NA_real_,
                OpenGapSpace = NA_real_, ClosedGapSpace = NA_real_,
                Euphotic = NA_real_, Oligophotic = NA_real_, ENL2 = NA_real_))
  }
  out
}

# Count occupied heights using the original right-closed R hist() bins.
voxel_histogram <- function(z, breaks) graphics::hist(z, breaks, plot = FALSE)$counts

# Use the pinned dense grid, occupancy ratios, histogram and Lefsky calculations.
metrics_voxels_legacy <- function(x, y, z, vox_size, zmin, enl = FALSE) {
  
  vn <- NA_integer_
  vFRall <- vFRcanopy <- NA_real_
  
  # if (length(z) > 2) {
    
    vox <- create_voxels(x = x, y = y, z = z, vox_size = vox_size, zmin = zmin)
    
    #if not null (i.e. if there were enough points to create voxels)
    
    if(!is.null(vox)) {
      
      vox_filled <- vox[!is.na(vox$n),]
      
      vn <- nrow(vox_filled)
      
      # FR (filling ratio, number of voxels with data to the number of all possible voxels)
      vFRall <- nrow(vox_filled) / nrow(vox) * 100
      
      #FR under canopy (limit the filling ratio calculations with the top of the canopy)
      vox2 <- vox |>
        dplyr::filter(!is.na(n)) |>         #remove empty voxels
        dplyr::group_by(X, Y) |>             #for each X and Y...
        dplyr::summarise(zmax = max(Z), .groups = "keep") |>   #...find the highest voxel
        dplyr::right_join(vox, by=c("X", "Y")) |>            #combine with original voxel data
        dplyr::filter(Z <= zmax)              #remove empty voxels above canopy
      
      vFRcanopy <- nrow(vox2[!is.na(vox2$n),])  / nrow(vox2) * 100
      
      mhist <- metrics_voxstructure(z = vox_filled$Z, vox_size = vox_size)
      
      mlefsky <- metrics_lefsky(x = vox$X, y = vox$Y, z = vox$Z, n=vox$n)
      
    # } else {
    #   
    #   mhist <- lidRmetrics:::metrics_voxstructure(z = NA) #this is temporary fix
    #   mlefsky <- lidRmetrics:::metrics_lefsky(x = NA, y = NA, z = NA, n=NA) #this is temporary fix
    #   
    # }
    
    
    output = list(vn = vn,
                  vFRall = vFRall,
                  vFRcanopy = vFRcanopy)
    
    output <- c(output, mhist, mlefsky)
    if (enl) {
      heights <- vox_filled$Z
      output$ENL2 <- NA_real_
      if (length(heights) && all(is.finite(heights))) {
        mass <- tabulate(match(heights, unique(heights)))
        output$ENL2 <- length(heights)^2 / sum(as.double(mass)^2)
      }
    }
    
    return(output)
  }
  
}

#' @rdname metrics_voxels
#' @export
.metrics_voxels = ~metrics_voxels(X,Y,Z,1)












