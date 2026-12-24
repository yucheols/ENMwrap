#' Plot prediction layers with an optional polygon overlay
#'
#' @param preds A prediction SpatRaster.
#' @param poly Optional sf or SpatVector polygons, or a legacy data frame with
#'   long, lat and group in the grid CRS.
#' @param ncol,nrow Optional facet dimensions.
#' @param colors Fill gradient.
#' @param high,low Numeric labels for the suitability legend.
#' @param pred.names One panel label per prediction layer.
#' @param max_cells Target maximum grid size per panel for display. Set Inf
#'   for full resolution. The original raster is never modified.
#' @return A ggplot object.
#' @export
plot_preds <- function(preds, poly = NULL, ncol = NULL, nrow = NULL,
                       colors = c("#2b83ba", "#abdda4", "#ffffbf", "#fdae61", "#4f05d7"),
                       high = 0.9, low = 0.1, pred.names = names(preds), max_cells = 100000L) {
  .ew_env(preds, "preds")
  .ew_names(pred.names, terra::nlyr(preds), "pred.names")
  if (!identical(max_cells, Inf)) max_cells <- .ew_count(max_cells, "max_cells")
  .ew_check(is.numeric(low) && length(low) == 1L && is.finite(low) && is.numeric(high) &&
              length(high) == 1L && is.finite(high) && low < high, "low and high must be finite with low < high.")
  .ew_check(is.character(colors) && length(colors) >= 2L, "Supply at least two colors.")

  # Sample large grids regularly for display only. The original maps remain
  # available at full resolution for numerical summaries.
  grid <- preds
  if (terra::ncell(preds) > max_cells) {
    grid <- terra::spatSample(preds, size = max_cells, method = "regular", as.raster = TRUE)
  }

  # Lay out one row per cell and layer. Repeat the same coordinates for each
  # column of values and use factor levels to keep the panel order.
  n <- terra::ncell(grid)
  xy <- terra::xyFromCell(grid, seq_len(n))
  tab <- data.frame(x = rep(xy[,1], times = length(pred.names)),
                    y = rep(xy[,2], times = length(pred.names)),
                    value = as.vector(terra::values(grid, mat = TRUE)),
                    variable = factor(rep(pred.names, each = n), levels = pred.names))

  # Share one colour scale across panels. Low and high mark legend breaks
  # without clipping the suitability values.
  lonlat <- terra::is.lonlat(preds)
  p <- ggplot2::ggplot(tab, ggplot2::aes(x = .data$x, y = .data$y)) +
    ggplot2::geom_raster(ggplot2::aes(fill = .data$value)) +
    ggplot2::facet_wrap(~variable, ncol = ncol, nrow = nrow) +
    ggplot2::scale_fill_gradientn(colours = colors, na.value = "transparent", name = "Suitability",
                                  breaks = c(low, high), labels = c(paste("Low", low), paste("High", high))) +
    ggplot2::labs(x = if (lonlat) "Longitude" else "Easting", y = if (lonlat) "Latitude" else "Northing") +
    ggplot2::theme_bw() +
    ggplot2::theme(strip.text = ggplot2::element_text(face = "italic"),
                   panel.grid = ggplot2::element_blank())

  # Transform spatial boundaries to the grid CRS and keep the map extent fixed
  # even when the polygons extend beyond it.
  if (!is.null(poly) && (inherits(poly, "sf") || inherits(poly, "sfc") || inherits(poly, "SpatVector"))) {
    polygons <- .ew_polygon(poly, preds)
    return(p + ggplot2::geom_sf(data = polygons, inherit.aes = FALSE, colour = "black",
                                linewidth = 0.4, fill = NA) +
             ggplot2::coord_sf(crs = sf::st_crs(polygons), expand = FALSE,
                               xlim = c(terra::xmin(preds), terra::xmax(preds)),
                               ylim = c(terra::ymin(preds), terra::ymax(preds))))
  }

  # Plain coordinate tables have no CRS. Their vertices must already use the
  # grid coordinates, with group identifying each polygon.
  if (!is.null(poly)) {
    .ew_check(is.data.frame(poly) && all(c("long", "lat", "group") %in% names(poly)),
              "Use sf or SpatVector polygons or a long, lat, group data frame.")
    p <- p + ggplot2::geom_polygon(data = poly, inherit.aes = FALSE, fill = NA, colour = "black",
                   linewidth = 0.4, mapping = ggplot2::aes(x = .data$long, y = .data$lat, group = .data$group))
  }
  p + ggplot2::coord_equal(expand = FALSE, xlim = c(terra::xmin(preds), terra::xmax(preds)),
                            ylim = c(terra::ymin(preds), terra::ymax(preds)))
}
