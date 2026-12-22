#' Compare two continuous suitability maps
#'
#' @param layer.a,layer.b Aligned single-layer SpatRasters.
#' @param method Dubos gives absolute change in total suitability relative
#'   to layer.a. Schoener gives 100 times one minus Schoener's D, using
#'   normalized predictions over cells with data in both maps.
#' @param verbose Report the result.
#' @return Numeric percent difference.
#' @export
calc_pred_diff <- function(layer.a, layer.b, method, verbose = FALSE) {
  .ew_choice(method, c("Dubos", "Schoener"), "method")
  .ew_flag(verbose, "verbose")
  .ew_env(layer.a, "layer.a")
  .ew_env(layer.b, "layer.b")
  .ew_check(terra::nlyr(layer.a) == 1L && terra::nlyr(layer.b) == 1L,
            "Supply exactly one layer per map.")
  .ew_same_grid(layer.a, layer.b, "Prediction maps")
  total <- function(x) terra::global(x, "sum", na.rm = TRUE)[1L, 1L]
  if (method == "Dubos") {
    a <- total(layer.a)
    b <- total(layer.b)
    .ew_check(is.finite(a) && a > 0 && is.finite(b) && terra::global(layer.b, "notNA")[1, 1] > 0,
              "Dubos requires a positive reference sum and finite data in both layers.")
    value <- 100 * abs(a - b) / a
  } else {
    standardize <- function(x, y) {
      x <- terra::mask(x, y)
      lower <- terra::global(x, "min", na.rm = TRUE)[1L, 1L]
      .ew_check(is.finite(lower), "Schoener requires overlapping cells with finite values.")
      if (lower < 0) x <- x - lower + 1e-20
      denom <- total(x)
      .ew_check(is.finite(denom) && denom > 0, "Schoener requires positive totals on the common mask.")
      x / denom
    }
    value <- 50 * total(abs(standardize(layer.a, layer.b) - standardize(layer.b, layer.a)))
  }
  if (verbose) message(method, " difference is ", signif(value, 5), "%.")
  value
}
