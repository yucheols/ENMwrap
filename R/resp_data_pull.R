#' Extract partial responses from a fitted MaxEnt model
#'
#' @param sp.name Species label.
#' @param model Single fitted MaxEnt model from the models element of a tuning result.
#' @param names.var Predictor names, in the desired panel order.
#' @param nsteps Resolution passed to predicts partialResponse.
#' @return Data frame with x, y, var and Species for [plot_response()].
#' @export
resp_data_pull <- function(sp.name, model, names.var, nsteps = 25L) {
  .ew_names(sp.name, 1L, "sp.name")
  .ew_check(inherits(model, "MaxEnt_model"), "Supply one fitted predicts MaxEnt_model, e.g. fit$models[[1]].")
  .ew_names(names.var, length(names.var), "names.var")
  .ew_check(length(names.var) > 0L, "Select at least one variable.")
  nsteps <- .ew_count(nsteps, "nsteps", 3L)

  # Use the fitted model's training values to determine each predictor's range.
  # MaxEnt stores background values in the absence slot.
  data <- rbind(methods::slot(model, "presence"), methods::slot(model, "absence"))
  missing <- setdiff(names.var, names(data))
  .ew_check(!length(missing), "Unknown predictor(s) ", paste(missing, collapse = ", "), ".")
  constant <- vapply(data[names.var], function(x) length(unique(x)) < 2L, logical(1))
  .ew_check(!any(constant), "No response range for ", paste(names.var[constant], collapse = ", "), ".")

  # Compute partial responses for the requested variables without opening a
  # plot. Label any prediction error with the species name.
  .ew_java()
  curves <- .ew_context(sp.name, predicts::partialResponse(model, data = data, var = names.var,
                                                         nsteps = nsteps, plot = FALSE))

  # Stack the curves in request order and retain both labels so plot_response()
  # can separate predictors and species.
  parts <- lapply(names.var, function(v) {
    d <- curves[[v]]
    data.frame(x = d[[1L]], y = d[[2L]], var = v, Species = sp.name)
  })
  do.call(rbind, parts)
}
