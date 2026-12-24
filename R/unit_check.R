#' Compare sampled environmental maxima by predictor name
#'
#' @param ref.env,proj.env Calibration and projection SpatRasters in a common CRS.
#' @param n Number of reference cells to sample without replacement.
#' @return Data frame with ref.max, proj.max and var.name. Both maxima use
#'   the same complete sampled locations. They are a diagnostic, not a unit conversion.
#' @export
unit_check <- function(ref.env, proj.env, n) {
  .ew_env(ref.env, "ref.env")
  .ew_env(proj.env, "proj.env")
  n <- .ew_count(n, "n")

  # The grids can differ in resolution or extent. Compare numeric predictors
  # with the same names in a common coordinate system.
  .ew_check(.ew_crs(ref.env) == .ew_crs(proj.env), "Both grids must use the same CRS for coordinate sampling.")
  .ew_check(setequal(names(ref.env), names(proj.env)), "Predictor names must match between the two grids.")
  .ew_check(!any(terra::is.factor(ref.env)) && !any(terra::is.factor(proj.env)),
            "Maxima require numeric predictor layers.")
  vars <- sort(names(ref.env))

  # Sample complete reference cells, then use their centre coordinates to find
  # the corresponding values on the projection grid.
  cells <- .ew_draw(.ew_mask(ref.env), n)
  a <- terra::extract(ref.env, cells)[vars]
  b <- terra::extract(proj.env, terra::xyFromCell(ref.env, cells))[vars]

  # Use only paired observations for both maxima. Large differences can flag
  # inconsistent units for review.
  complete <- stats::complete.cases(a, b)
  .ew_check(any(complete), "No sampled points overlap complete projection data. Check extent and CRS.")
  col_max <- function(d) vapply(d[complete, , drop = FALSE], max, numeric(1L))
  data.frame(ref.max = col_max(a), proj.max = col_max(b), var.name = vars, row.names = NULL)
}
