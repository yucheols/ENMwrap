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

  # Both comparisons expect two single-layer maps on the same grid.
  .ew_env(layer.a, "layer.a")
  .ew_env(layer.b, "layer.b")
  .ew_check(terra::nlyr(layer.a) == 1L && terra::nlyr(layer.b) == 1L,
            "Supply exactly one layer per map.")
  .ew_same_grid(layer.a, layer.b, "Prediction maps")
  total <- function(x) terra::global(x, "sum", na.rm = TRUE)[1L, 1L]
  if (method == "Dubos") {
    # Sum each map over its own available cells. Express the absolute change in
    # total suitability as a percentage of the reference total.
    a <- total(layer.a)
    b <- total(layer.b)
    .ew_check(is.finite(a) && a > 0 && is.finite(b) && terra::global(layer.b, "notNA")[1, 1] > 0,
              "Dubos requires a positive reference sum and finite data in both layers.")
    value <- 100 * abs(a - b) / a
  } else {
    # For Schoener's measure, use only cells with values in both maps. If a
    # map has a negative minimum, shift the whole map before normalising it
    # to sum to one.
    standardize <- function(x, y) {
      x <- terra::mask(x, y)
      lower <- terra::global(x, "min", na.rm = TRUE)[1L, 1L]
      .ew_check(is.finite(lower), "Schoener requires overlapping cells with finite values.")
      if (lower < 0) x <- x - lower + 1e-20
      denom <- total(x)
      .ew_check(is.finite(denom) && denom > 0, "Schoener requires positive totals on the common mask.")
      x / denom
    }

    # Half the sum of absolute differences is 1 - D. Return it as a percentage,
    # with zero for identical distributions.
    value <- 50 * total(abs(standardize(layer.a, layer.b) - standardize(layer.b, layer.a)))
  }
  if (verbose) message(method, " difference is ", signif(value, 5), "%.")
  value
}
