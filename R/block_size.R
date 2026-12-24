#' Estimate spatial block sizes from environmental autocorrelation
#'
#' @param points Coordinate tables in the grid CRS, typically background points.
#' @param raster Continuous environmental SpatRaster.
#' @param num_sample Maximum number of distinct complete cells sampled per set.
#' @param crs Optional CRS identifier for the coordinates. It must agree with the grid.
#' @return List of median fitted variogram ranges in metres for [fold_maker()].
#' @details Uses the variogram approach of blockCV on environmental values at
#'   supplied cells. A constant presence indicator cannot estimate a useful
#'   range. Constant layers are skipped with a warning. Use set.seed for sampling.
#' @export
block_size <- function(points, raster, num_sample = 5000L, crs = NULL) {
  .ew_env(raster, "raster")
  num_sample <- .ew_count(num_sample, "num_sample", 3L)

  # Variogram ranges must translate to metres for fold_maker(). Check the
  # grid's CRS and restrict the fit to continuous predictors.
  target <- .ew_crs(raster)
  if (!is.null(crs)) .ew_check(sf::st_crs(crs) == target,
                              "crs must match the environmental grid. Transform the coordinates first.")
  .ew_check(!any(terra::is.factor(raster)), "Use continuous predictors to estimate block size.")
  .ew_check(requireNamespace("automap", quietly = TRUE), "Install automap to estimate spatial ranges.")
  geographic <- terra::is.lonlat(raster)
  .ew_check(geographic || target$units_gdal %in% c("metre", "meter", "m"),
            "Use a geographic CRS or a projected CRS measured in metres.")

  # Use one observation per occupied cell. Cap the sample after removing
  # incomplete cells to limit the number of point pairs in each fit.
  .ew_each(.ew_list(points, "points"), "block size", function(d, i) {
    xy <- .ew_coords(d)
    cells <- unique(terra::cellFromXY(raster, as.matrix(xy)))
    cells <- cells[!is.na(cells)]
    .ew_check(length(cells) >= 3L, "Need at least three occupied grid cells for a variogram.")
    z <- terra::extract(raster, cells)
    good <- which(stats::complete.cases(z))
    .ew_check(length(good) >= 3L, "Fewer than three complete grid cells. Check the CRS and mask.")
    if (length(good) > num_sample) good <- good[sample.int(length(good), num_sample)]
    z <- z[good, , drop = FALSE]
    coords <- as.data.frame(terra::xyFromCell(raster, cells[good]))
    pts <- sf::st_as_sf(coords, coords = c("x", "y"), crs = target)

    # A constant predictor has no spatial variation to model.
    varies <- vapply(z, function(v) diff(range(v)) > 0, logical(1))
    .ew_check(any(varies), "All predictors are constant at these cells. Use a larger sample or region.")
    if (!all(varies)) warning("Skipping constant predictors ", paste(names(z)[!varies], collapse = ", "),
                              call. = FALSE)
    # Match the distance convention of gstat. Geographic distances are in km.
    bb <- sf::st_bbox(pts)
    corners <- sf::st_sfc(sf::st_point(unname(bb[1:2])), sf::st_point(unname(bb[3:4])), crs = target)
    diagonal <- as.numeric(sf::st_distance(corners)[1L, 2L])
    unit_scale <- if (geographic) 1000 else 1
    cutoff <- 0.35 * diagonal / unit_scale

    # Fit each varying predictor separately using the same distance cutoff.
    # Convert its fitted range back to metres before combining predictors.
    ranges <- vapply(names(z)[varies], function(key) .ew_context(key, {
      pts$target <- z[[key]]
      fit <- automap::autofitVariogram(target ~ 1, input_data = pts, cutoff = cutoff)
      r <- fit$var_model$range[2L] * unit_scale
      .ew_positive(r, "Fitted range in metres")
      r
    }), numeric(1))

    # Use the median range as the suggested block width for this point set.
    stats::median(ranges)
  })
}
