#' Three-dimensional gliding-box lacunarity
#'
#' Measure how much binary voxel occupancy varies among overlapping cubic
#' windows at each requested scale.
#'
#' @inheritParams metrics_boxdim
#' @param vox_size Finite positive edge length of a base voxel, in metres.
#' @param box_sizes Distinct positive whole numbers giving window edge lengths
#'   in voxels. For example, a size of 4 with \code{vox_size = 0.5} uses a 2 m box.
#' @param dimensions Optional XYZ vector of three positive whole numbers giving
#'   the domain dimensions in voxels. With \code{NULL}, use the smallest
#'   rectangular grid containing the retained occupied voxels. When supplied,
#'   \code{origin} is the lower corner of the domain and points outside the
#'   domain are excluded. The domain includes its lower faces and excludes its
#'   upper faces.
#' @return A named list of raw lacunarity values in order of increasing window
#'   size, such as \code{Lac_2vox}. Sizes that exceed a domain dimension and
#'   selections with no occupied voxels return \code{NA_real_}.
#' @details Voxel indices are the floor of \code{(coordinate - origin) / vox_size}.
#'   Each occupied voxel contributes one unit of mass. Each window moves in
#'   one-voxel steps and must fit entirely inside the domain. Lacunarity is
#'   \eqn{E[M^2] / E[M]^2}, where \eqn{M} is the mass of a window and the moments
#'   include empty windows. Uniform nonzero mass gives a value of one.
#'
#'   Use a fixed footprint and height extent, matching voxel and window sizes,
#'   and consistent height filtering for comparisons between pixels or surveys.
#'   For regular pixels, set \code{origin} to each pixel's lower XY corner and
#'   a common lower Z bound. Unsampled voxels count as unoccupied, so occlusion
#'   and sampling density can affect the results. The summed-volume grid is
#'   limited to 256 MiB per call including its zero border. Use coarser voxels or
#'   a smaller domain if the limit is exceeded.
#' @section Acknowledgments:
#'   We thank the authors and contributors of
#'   \href{https://github.com/ElliottSmeds/lacunr}{lacunr} for making their work
#'   openly available. Their fixed-boundary implementation served as the
#'   reference for validating this metric.
#' @references Allain, C., and Cloitre, M. (1991). Characterizing the lacunarity
#'   of random and deterministic fractal sets. Physical Review A, 44, 3552--3558.
#'   \doi{10.1103/PhysRevA.44.3552}.
#'
#'   Smeds, E., Cooper, Z., and Bentley, L. P. (2025). lacunr: Efficient 3D
#'   lacunarity for voxelized LiDAR data from forested ecosystems. Methods in
#'   Ecology and Evolution. \doi{10.1111/2041-210X.70126}.
#' @export
#' @examples
#' metrics_lacunarity(c(0, 1), c(0, 0), c(0, 0), vox_size = 1,
#'                    box_sizes = c(1, 2), dimensions = c(4, 2, 2))
metrics_lacunarity <- function(x, y, z, vox_size, box_sizes, zmin = NA,
                               origin = c(0, 0, 0), dimensions = NULL) {
  if (!all(vapply(list(x, y, z), is.vector, logical(1), mode = "numeric")) ||
      !all(is.finite(x)) || !all(is.finite(y)) || !all(is.finite(z))) {
    stop("x, y and z must be finite numeric vectors.", call. = FALSE)
  }
  if (length(x) != length(y) || length(x) != length(z)) {
    stop("x, y and z must have the same length.", call. = FALSE)
  }
  if (!is.vector(vox_size, "numeric") || length(vox_size) != 1L ||
      !is.finite(vox_size) || vox_size <= 0) {
    stop("vox_size must be a finite, positive number.", call. = FALSE)
  }
  positive_integers <- function(values) {
    is.vector(values, "numeric") && length(values) > 0L &&
      all(is.finite(values) & values >= 1 & values <= .Machine$integer.max &
            values == trunc(values))
  }
  if (!positive_integers(box_sizes) || anyDuplicated(box_sizes)) {
    stop("box_sizes must contain distinct, positive integers.", call. = FALSE)
  }
  if (length(zmin) != 1L ||
      !(is.vector(zmin, "numeric") || identical(zmin, NA)) ||
      is.nan(zmin) || is.infinite(zmin)) {
    stop("zmin must be a finite number or NA.", call. = FALSE)
  }
  if (!is.vector(origin, "numeric") || length(origin) != 3L || any(!is.finite(origin))) {
    stop("origin must contain three finite numeric XYZ coordinates.", call. = FALSE)
  }
  if (!is.null(dimensions) && (length(dimensions) != 3L || !positive_integers(dimensions))) {
    stop("dimensions must contain three positive integers or be NULL.", call. = FALSE)
  }

  box_sizes <- sort(as.integer(box_sizes))
  values <- lacunarity_cpp(x, y, z, vox_size, box_sizes, zmin, origin, as.integer(dimensions))
  values[is.nan(values)] <- NA_real_
  names(values) <- paste0("Lac_", box_sizes, "vox")
  as.list(values)
}
