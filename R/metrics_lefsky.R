#' Canopy volume classes
#' 
#' Canopy volume classes based on Lefsky et al 1999 (see references), modified. A voxel representation of a forest stand
#' is divided into four classes including: open gap space, closed gap space, euphotic zone, and oligophotic zone. 
#' This function is meant to be used within metrics_voxels.
#' 
#' @name metrics_lefsky
#' @keywords internal
#' @param x,y,z Numeric voxel coordinates in the same units as the grid,
#'   typically metres.
#' @param n Point count in each voxel. Use \code{NA} for an empty voxel.
#' @return A named list of class percentages. Columns without occupied voxels
#'   are excluded. Absent classes and grids of at most two voxels give
#'   missing percentages. Occupied voxels at or above 0.65 times their
#'   column maximum are euphotic.
#' @references 
#' Lefsky, M. A., Cohen, W. B., Acker, S. A., Parker, G. G., Spies, T. A., & Harding, D. (1999). Lidar Remote Sensing of the Canopy Structure and Biophysical Properties of Douglas-Fir Western Hemlock Forests. Remote Sensing of Environment, 70(3), 339-361. doi:10.1016/S0034-4257(99)00052-8
#' @examples
#' lidRmetrics:::metrics_lefsky(c(0, 0, 0, 1), c(0, 0, 0, 0), c(1, 2, 3, 1),
#'                             c(2L, NA_integer_, 1L, 1L))


metrics_lefsky <- function(x, y, z, n) {
  
  OpenGapSpace <- ClosedGapSpace <- Euphotic <- Oligophotic <- NA_real_
  
  if (length(z) > 2) {
  
  dvox <-  data.table::data.table(X=x, Y=y, Z=z, n=n)
  
  dvox_top <- dvox %>% 
    dplyr::filter(!is.na(n)) %>%
    dplyr::group_by(X, Y) %>%
    dplyr::summarise(Zmax = max(Z), .groups = "keep")
  
  
  vox_stats <- dvox %>% 
    dplyr::left_join(dvox_top, by = c("X", "Y")) %>%
    dplyr::filter(!is.na(Zmax)) %>%
    dplyr::mutate(class = 
                    dplyr::case_when(
               Z > Zmax & is.na(n) ~ "OpenGapSpace",       #empty voxels above canopy
               Z < Zmax & is.na(n) ~ "ClosedGapSpace",     #empty voxels below canopy
               Z >= 0.65 * Zmax & !is.na(n) ~ "Euphotic", # occupied voxels at or above 0.65 * Zmax
               Z < 0.65 * Zmax & !is.na(n) ~ "Oligophotic"             #filled voxels in the lower section of the canopy
               # TRUE ~ "Oligophotic"                        
             )) %>% 
    dplyr::group_by(class) %>%
    dplyr::count() %>%
    dplyr::ungroup() %>%
    dplyr::mutate(perc = n/sum(n) * 100) %>%
    dplyr::select(-n)
  
  
  #ensure all classes are reported, NA if empty:
  all_classes <- c("OpenGapSpace", "ClosedGapSpace", "Euphotic", "Oligophotic")
  
  vox_stats <- dplyr::tibble(class = all_classes) %>%
    dplyr::left_join(vox_stats, by = "class")
  
  out <- vox_stats %>% tidyr::pivot_wider(names_from = class, values_from = perc) %>% #, names_glue = "{.value}_{class}") %>%
    as.list()
  
  } else {
    out <- list(OpenGapSpace=OpenGapSpace, ClosedGapSpace=ClosedGapSpace, Euphotic=Euphotic, Oligophotic=Oligophotic)
  }
  
  return(out)
}


