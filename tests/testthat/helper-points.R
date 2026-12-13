# Regular XY coverage with a repeatable mix of ground, midstorey, and canopy.
metric_points <- function() {
  xy <- expand.grid(x = seq(0.25, 7.25), y = seq(0.25, 7.25))
  id <- seq_len(nrow(xy))
  returns <- rep(c(1L, 1L, 2L, 1L, 2L, 3L, 1L, 1L), length.out = length(id))
  totals <- rep(c(1L, 2L, 2L, 3L, 3L, 3L, 1L, 1L), length.out = length(id))
  c(as.list(xy), list(
    z = round(c(0.3, 4, 12, 20)[(id %% 4L) + 1L] + id %% 13L / 20, 2),
    i = as.integer(10 + id %% 29L),
    ReturnNumber = returns, NumberOfReturns = totals
  ))
}

metric_las <- function(points) {
  lidR::LAS(data.frame(
    X = points$x, Y = points$y, Z = points$z, Intensity = points$i,
    ReturnNumber = points$ReturnNumber, NumberOfReturns = points$NumberOfReturns
  ))
}
