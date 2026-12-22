#' Split a species table into coordinate tables in the requested order
#'
#' @param occs_df Data frame with a species column and numeric coordinates.
#' @param spp_list Species names to retain, in the desired order.
#' @param long_col,lat_col Names of the x and y columns.
#' @return Named list of two-column tables. Missing coordinates are left for [na_cleaner()].
#' @export
make_occs_list <- function(occs_df, spp_list, long_col, lat_col) {
  .ew_check(is.data.frame(occs_df) && "species" %in% names(occs_df),
            "occs_df needs a species column.")
  spp <- unlist(spp_list, use.names = FALSE)
  .ew_check(length(spp) > 0L, "Supply at least one species.")
  .ew_names(spp, length(spp), "spp_list")
  xy <- .ew_coords(occs_df, "occs_df", c(long_col, lat_col), allow_na = TRUE)
  group <- factor(as.character(occs_df$species), levels = spp)
  idx <- split(seq_len(nrow(xy)), group, drop = FALSE)
  empty <- names(idx)[lengths(idx) == 0L]
  .ew_check(!length(empty), "No records for ", paste(empty, collapse = ", "), ".")
  lapply(idx, function(i) xy[i, , drop = FALSE])
}
