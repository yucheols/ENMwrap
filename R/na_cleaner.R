#' Remove incomplete locations before partitioning
#'
#' @param pts A coordinate data frame or list of data frames.
#' @param envs Environmental SpatRaster.
#' @param x,y Names of the x and y columns in the grid CRS.
#' @param drop Return a data frame for a single set. Set FALSE to always get a list.
#' @param verbose Report retained row counts.
#' @return Clean coordinates in original row order with the requested column names.
#' @export
na_cleaner <- function(pts, envs, x, y, drop = TRUE, verbose = FALSE) {
  .ew_env(envs, "envs")
  .ew_flag(drop, "drop")
  .ew_flag(verbose, "verbose")

  # Process a single table and a list the same way. For each set, remove
  # invalid coordinates and points outside complete predictor coverage.
  sets <- .ew_list(pts, "pts")
  out <- .ew_each(sets, "pts", function(d, i) {
    clean <- .ew_clean_xy(d, envs, c(x, y), "pts")
    if (verbose) message("Set ", i, " retained ", nrow(clean), " of ", nrow(d), " rows.")
    clean
  })

  # Unwrap a single table only when drop is TRUE.
  if (drop && length(out) == 1L) out[[1L]] else out
}
