#' Estimate a sampling bias surface on the environmental grid
#'
#' @param targ.pts Target-group coordinates in the grid CRS.
#' @param envs A SpatRaster. The first layer supplies the grid geometry.
#' @param poly Optional sf or SpatVector polygon limiting the surface.
#' @return Single-layer SpatRaster of kernel density, for [bg_sampler()].
#' @details Each occupied cell contributes once. The density bandwidth uses
#'   grid coordinate units. Use a suitable projected CRS for metric bandwidths.
#' @export
get_bias_grid <- function(targ.pts, envs, poly = NULL) {
  .ew_env(envs, "envs")

  # Use the first layer as the template for the sampling weights.
  grid <- envs[[1L]]
  .ew_check(nrow(grid) > 1L && ncol(grid) > 1L, "Bias estimation needs at least two rows and columns.")

  # Use each occupied cell's centre once so repeated records at one site
  # cannot inflate the estimated sampling density.
  pts <- .ew_coords(targ.pts, "targ.pts")
  ids <- unique(terra::cellFromXY(grid, as.matrix(pts)))
  .ew_check(!anyNA(ids), "targ.pts contains coordinates outside envs. Clean the points or check the CRS.")
  xy <- terra::xyFromCell(grid, ids)
  .ew_check(nrow(xy) >= 2L && all(apply(xy, 2L, stats::sd) > 0),
            "Bias estimation needs occupied cells that vary in both x and y.")

  # Set the density limits at the centres of the outermost cells.
  lim <- c(terra::xFromCol(grid, c(1, ncol(grid))), terra::yFromRow(grid, c(nrow(grid), 1)))
  kde <- .ew_context("Bias density", MASS::kde2d(xy[,1], xy[,2], n = c(ncol(grid), nrow(grid)), lims = lim))
  # KDE rows advance in x and its columns advance south to north.
  # Reverse the y order so terra receives the northernmost row first.
  vals <- as.vector(kde$z[, rev(seq_len(nrow(grid))), drop = FALSE])
  out <- terra::setValues(terra::rast(grid), vals)

  # An optional study boundary must leave positive weight for bg_sampler().
  if (!is.null(poly)) out <- terra::mask(out, terra::vect(.ew_polygon(poly, grid)), touches = FALSE)
  .ew_check(isTRUE(terra::global(out, "max", na.rm = TRUE)[1,1] > 0),
            "No positive bias values remain inside the supplied region.")
  names(out) <- "bias"
  out
}
