#' Calculate environmental similarity for one or more projection scenarios
#'
#' @param proj.env A scenario SpatRaster or list of scenario SpatRasters.
#' @param proj.names One label per scenario.
#' @param ref.env Calibration SpatRaster.
#' @param occs Reference coordinates in the calibration grid CRS.
#' @return SpatRaster with one MESS layer per scenario. Negative cells indicate
#'   environmental extrapolation. Cells missing any predictor remain NA.
#' @export
do_mess <- function(proj.env, proj.names, ref.env, occs) {
  .ew_env(ref.env, "ref.env")

  # Treat a single scenario as a one-element list so it follows the same checks
  # and naming rules as a batch.
  if (inherits(proj.env, "SpatRaster")) proj.env <- list(proj.env)
  .ew_check(is.list(proj.env) && length(proj.env) > 0L, "Supply at least one projection grid.")
  .ew_names(proj.names, length(proj.env), "proj.names")
  .ew_check(!any(terra::is.factor(ref.env)), "MESS requires continuous predictors.")

  # Scenarios must stack on one grid. The reference grid can differ because it
  # supplies values at occurrence locations.
  vars <- names(ref.env)
  for (i in seq_along(proj.env)) {
    x <- proj.env[[i]]
    .ew_env(x, proj.names[i])
    .ew_check(setequal(vars, names(x)) && !any(terra::is.factor(x)), proj.names[i],
              " must contain the same continuous predictors as ref.env.")
    if (i > 1L) .ew_same_grid(proj.env[[1L]], x, "Projection scenarios")
  }

  # Use complete occurrence records to define the reference distribution. Each
  # predictor needs a nonzero range for the similarity calculation.
  ref <- terra::extract(ref.env, .ew_coords(occs), ID = FALSE)
  ref <- as.matrix(ref[stats::complete.cases(ref), , drop = FALSE])
  .ew_check(nrow(ref) > 1L, "MESS needs at least two complete reference locations.")
  bad <- apply(ref, 2L, function(v) !all(is.finite(v)) || diff(range(v)) <= 0)
  .ew_check(!any(bad), "MESS needs a finite, nonzero range for ", paste(vars[bad], collapse = ", "), ".")

  # Match predictor order to the reference matrix and request one combined MESS
  # layer per scenario. Mask cells missing any predictor.
  layers <- lapply(seq_along(proj.env), function(i) .ew_context(proj.names[i], {
    grid <- proj.env[[i]][[vars]]
    out <- predicts::mess(grid, ref, full = FALSE)
    terra::mask(out, .ew_mask(grid))
  }))
  .ew_layers(layers, proj.names)
}
