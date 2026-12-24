#' Measure the area of predicted presence in square kilometres
#'
#' @param bin.stack A binary SpatRaster from [bin_maker()].
#' @param bin.labs Names for the output values.
#' @param digits Number of decimal places.
#' @param method Use median for the historical number of occupied cells
#'   times their median area. Use sum for the sum of individual cell areas.
#' @param numeric.only Return numeric square kilometres instead of formatted strings.
#' @return List of labelled strings, or a named numeric vector. An empty
#'   presence map has area zero. All-NA maps return NA.
#' @export
calc_ranges <- function(bin.stack, bin.labs = names(bin.stack), digits = 0L,
                        method = "median", numeric.only = FALSE) {
  .ew_env(bin.stack, "bin.stack")
  .ew_crs(bin.stack)
  .ew_choice(method, c("median", "sum"), "method")
  .ew_flag(numeric.only, "numeric.only")
  .ew_names(bin.labs, terra::nlyr(bin.stack), "bin.labs")
  .ew_check(is.numeric(digits) && length(digits) == 1L && is.finite(digits) &&
              digits == floor(digits), "digits must be a finite integer.")

  # All layers share a grid. Compute cell areas in square kilometres once,
  # independently of the missing cells in any particular map.
  area <- terra::cellSize(bin.stack[[1L]], mask = FALSE, unit = "km")
  km <- vapply(seq_len(terra::nlyr(bin.stack)), function(i) {
    x <- bin.stack[[i]]

    # Check the binary coding. An entirely missing map has unknown area (NA).
    # A valid map with no predicted presence has zero occupied area.
    invalid <- terra::global(x != 0 & x != 1, "sum", na.rm = TRUE)[1L, 1L]
    .ew_check(!isTRUE(invalid > 0), "Layer ", names(bin.stack)[i], " must contain only 0, 1 or NA.")
    if (terra::global(x, "notNA")[1L, 1L] == 0) return(NA_real_)

    # Sum the occupied cell areas directly, or estimate the total by
    # multiplying the count by their median area.
    if (method == "sum") return(terra::global(area * x, "sum", na.rm = TRUE)[1L, 1L])
    occupied <- terra::mask(area, x, maskvalues = c(0, NA))
    a <- terra::values(occupied, mat = FALSE, na.rm = TRUE)
    a <- a[is.finite(a)]
    if (length(a)) length(a) * stats::median(a) else 0
  }, numeric(1))

  # Round only the final areas and keep numeric values available for analysis.
  km <- stats::setNames(round(km, digits), bin.labs)
  if (numeric.only) return(km)
  lapply(seq_along(km), function(i) paste(bin.labs[i], km[i], "km2"))
}
