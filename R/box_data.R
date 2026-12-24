#' Reshape environmental values for a box plot
#'
#' @param sp.name Species label.
#' @param envs Environmental SpatRaster.
#' @param pts Coordinates in the grid CRS.
#' @return Long data frame with val, var and Species in layer and then point order.
#' @export
box_data <- function(sp.name, envs, pts) {
  .ew_names(sp.name, 1L, "sp.name")
  .ew_env(envs, "envs")
  .ew_check(!any(terra::is.factor(envs)), "Choose numeric layers for box plots.")

  # Extract all predictors in one call. R flattens the table column by column,
  # so repeat each predictor's name once per point to label the values.
  values <- terra::extract(envs, .ew_coords(pts), ID = FALSE)
  data.frame(val = unlist(values, use.names = FALSE), var = rep(names(values), each = nrow(values)),
             Species = sp.name)
}
