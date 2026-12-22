#' Retain one randomly chosen complete occurrence per grid cell
#'
#' @param occs_list Coordinate tables in species order.
#' @param envs A SpatRaster used for cell identity and missing-value checks.
#' @param long,lat Names of x and y columns in the grid CRS.
#' @param spp_list Species names in input order. Defaults to the list names.
#' @param keep Randomly select a record per cell or keep the first. Use
#'   set.seed before calling for reproducible random sampling.
#' @return Named list with species, x and y columns, accepted by [test_multisp()].
#' @export
occs_thinner <- function(occs_list, envs, long, lat, spp_list = names(occs_list), keep = "random") {
  .ew_env(envs, "envs")
  .ew_choice(keep, c("random", "first"), "keep")
  sets <- .ew_list(occs_list, "occs_list")
  spp <- unlist(spp_list, use.names = FALSE)
  .ew_names(spp, length(sets), "spp_list")
  names(sets) <- spp
  .ew_each(sets, "species", function(d, i) {
    xy <- .ew_clean_xy(d, envs, c(long, lat), "occurrences")
    cells <- terra::cellFromXY(envs, as.matrix(xy))
    idx <- which(!duplicated(cells))
    if (keep == "random" && length(idx) < nrow(xy)) {
      # A random permutation makes every row equally likely within its cell.
      perm <- sample.int(nrow(xy))
      idx <- perm[match(cells[idx], cells[perm])]
    }
    data.frame(species = spp[i], xy[idx, , drop = FALSE], row.names = NULL, check.names = FALSE)
  })
}
