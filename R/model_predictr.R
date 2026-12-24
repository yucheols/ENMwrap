#' Project one MaxEnt model across scenarios or multiple models on a single grid
#'
#' @param model A fitted predicts MaxEnt model or a list from [test_multisp()]
#'   or [test_multibg()].
#' @param preds.list For single2multi, a list of compatible scenario SpatRasters.
#'   For multi2single, a single populated SpatRaster.
#' @param pred.names One unique label per output map.
#' @param method Either single2multi or multi2single.
#' @param files Optional vector of new output file paths, one per map.
#' @return A multilayer SpatRaster containing the projected maps.
#' @export
model_predictr <- function(model, preds.list, pred.names, method, files = NULL) {
  # The list determines the output order. Vary the projection grid for one
  # model, or vary the fitted model on one shared grid.
  .ew_choice(method, c("single2multi", "multi2single"), "method")
  one <- method == "single2multi"
  batch <- if (one) preds.list else model
  .ew_check(is.list(batch) && !is.data.frame(batch) && length(batch) > 0L,
            if (one) "preds.list" else "model", " must be a non-empty list for ", method, ".")
  n <- length(batch)

  # Check every layer label and output path before writing any maps.
  .ew_names(pred.names, n, "pred.names")
  if (!is.null(files)) {
    .ew_names(files, n, "files")
    .ew_check(!any(file.exists(files)) && all(dir.exists(dirname(files))),
              "Supply new filenames in existing directories. Existing files will not be overwritten.")
  }

  # Pair inputs by index so both methods can use the same prediction loop.
  if (!one) .ew_env(preds.list, "preds.list")
  models <- if (one) rep(list(model), n) else model
  grids <- if (one) preds.list else rep(list(preds.list), n)

  # Check the predictors used to fit each model. Scenario grids must also align
  # so terra can stack the maps. Attach the output name to any error.
  for (i in seq_len(n)) .ew_context(pred.names[i], {
    m <- models[[i]]
    .ew_check(inherits(m, "MaxEnt_model"), "Expected a fitted predicts MaxEnt_model.")
    x <- grids[[i]]
    if (one) .ew_env(x, "Projection data")
    missing <- setdiff(colnames(methods::slot(m, "presence")), names(x))
    .ew_check(!length(missing), "Missing predictor layer(s) ", paste(missing, collapse = ", "), ".")
    if (one && i > 1L) {
      .ew_check(terra::compareGeom(grids[[1L]], x, stopOnError = FALSE),
                "Projection grids have different geometry or CRS. Align them explicitly or project separately.")
    }
  })

  # Check Java once before projecting the fitted models. Each prediction can go
  # straight to its own file without another tuning run.
  .ew_java()
  layers <- lapply(seq_len(n), function(i) .ew_context(pred.names[i], {
    predicts::predict(object = models[[i]], x = grids[[i]],
                      filename = if (is.null(files)) "" else files[i])
  }))

  # Combine the maps in input order and carry their labels into later analyses.
  out <- terra::rast(layers)
  names(out) <- pred.names
  out
}
