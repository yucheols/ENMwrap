#' Calculate observed MaxEnt thresholds at occurrence locations
#'
#' @param preds A single or multilayer prediction SpatRaster.
#' @param occs.list One common coordinate table, a list containing it, or
#'   one table per prediction layer. Thinned tables with species are accepted.
#' @param type Use mtp for minimum training presence, p10 for the original
#'   ENMwrap descending-rank convention. Missing values are omitted first.
#' @return A named list with one numeric threshold per layer.
#' @examples
#' x <- terra::rast(nrows = 3, ncols = 4, xmin = 0, xmax = 4, ymin = 0, ymax = 3)
#' terra::values(x) <- seq(0.05, 0.6, by = 0.05)
#' pts <- as.data.frame(terra::xyFromCell(x, c(2, 5, 8, 11)))
#' cutoffs <- get_thresh(x, pts, "mtp")
#' presence <- bin_maker(x, cutoffs, inclusive = TRUE)
#' calc_ranges(presence, method = "sum", numeric.only = TRUE)
#' @export
get_thresh <- function(preds, occs.list, type = "mtp") {
  .ew_env(preds, "preds")
  .ew_choice(type, c("mtp", "p10"), "type")

  # Match occurrence tables to layers by name when all labels agree. Otherwise
  # use the supplied order.
  sets <- .ew_list(occs.list, "occs.list")
  n <- terra::nlyr(preds)
  .ew_check(length(sets) %in% c(1L, n), "Supply one occurrence table or one per prediction layer (", n, ").")
  if (length(sets) > 1L && setequal(names(sets), names(preds))) sets <- sets[names(preds)]

  # Extract all layers together when they share the same sites. For different
  # sites, read just the matching layer for each table.
  shared <- length(sets) == 1L || all(vapply(sets, identical, logical(1), sets[[1L]]))
  if (shared) z <- terra::extract(preds, .ew_coords(sets[[1L]]), ID = FALSE)
  out <- lapply(seq_len(n), function(i) .ew_context(names(preds)[i], {
    v <- if (shared) z[[i]] else terra::extract(preds[[i]], .ew_coords(sets[[i]]), ID = FALSE)[[1L]]

    # Base both the minimum and the p10 rank on finite predictions only.
    v <- v[is.finite(v)]
    m <- length(v)
    .ew_check(m > 0L, "No finite occurrence predictions. Check coordinates, mask and CRS.")
    if (type == "mtp") min(v) else {
      # Keep ENMwrap's small-sample rule. Convert the descending rank to an
      # ascending index so a partial sort returns an observed value.
      descending <- if (m < 10L) max(1L, floor(0.9 * m)) else ceiling(0.9 * m)
      k <- m - descending + 1L
      sort.int(v, partial = k)[k]
    }
  }))
  stats::setNames(out, names(preds))
}
