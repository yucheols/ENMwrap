#' Convert continuous predictions to binary presence maps
#'
#' @param preds A prediction SpatRaster.
#' @param th Numeric thresholds or a list from [get_thresh()]. Supply one
#'   shared threshold or one per map. Matching names override order.
#' @param inclusive If TRUE, cells at the threshold count as present. The
#'   default uses strict greater-than, preserving the original cutoff.
#' @return Binary SpatRaster retaining names, geometry and missing cells.
#' @export
bin_maker <- function(preds, th, inclusive = FALSE) {
  .ew_env(preds, "preds")
  .ew_flag(inclusive, "inclusive")

  # Accept the named list from get_thresh() or numeric cutoffs.
  if (is.list(th)) .ew_check(all(lengths(th) == 1L), "Each threshold must be a scalar.")
  cuts <- unlist(th)
  n <- terra::nlyr(preds)
  .ew_check(is.numeric(cuts) && length(cuts) %in% c(1L, n) && all(is.finite(cuts)),
            "Supply one finite threshold or one per prediction layer (", n, ").")

  # Reuse one cutoff across all maps or put named cutoffs in layer order.
  if (length(cuts) == 1L) cuts <- rep(unname(cuts), n)
  if (!is.null(names(cuts))) {
    .ew_check(setequal(names(cuts), names(preds)), "Named thresholds must match prediction layer names.")
    cuts <- cuts[names(preds)]
  }

  # The inclusive option counts values exactly at the cutoff as present. Both
  # comparisons preserve missing cells and the original layer order.
  maps <- lapply(seq_len(n), function(i) {
    if (inclusive) preds[[i]] >= cuts[i] else preds[[i]] > cuts[i]
  })
  .ew_layers(maps, names(preds))
}
