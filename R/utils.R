# The .ew_ prefix identifies internal ENMwrap functions. The two test wrappers
# use these helpers through .ew_batch() in tuning.R. model_predictr() calls the
# shared checks directly. Other helpers prepare inputs or process output maps.

# Build one error message from the caller's arguments. .ew_check() and
# .ew_context() use this to report failures without printing the helper call.
.ew_stop <- function(...) stop(paste0(...), call. = FALSE)

# Require a single TRUE. Both tuning and projection use this guard to stop
# on invalid inputs, including checks that return NA, before expensive work.
.ew_check <- function(ok, ...) if (!isTRUE(ok)) .ew_stop(...)

# Require one supported option. .ew_batch() checks selection rules, strategies
# and partitions here. model_predictr() checks its projection method here.
.ew_choice <- function(x, choices, label) {
  .ew_check(is.character(x) && length(x) == 1L && x %in% choices,
            label, " must be one of ", paste(choices, collapse = ", "), ".")
}

# Require exactly n unique, non-empty labels. .ew_batch() uses them to match
# results to jobs, and model_predictr() uses them for map names and file paths.
.ew_names <- function(x, n, label) {
  .ew_check(is.character(x) && length(x) == n && !anyNA(x) &&
              all(nzchar(trimws(x))) && !anyDuplicated(x),
            label, " must contain ", n, " unique, non-empty name(s).")
}

# Evaluate code and return its result. On failure, prefix the error with the
# species or background in .ew_batch(), or the map name in model_predictr().
.ew_context <- function(label, code) {
  tryCatch(code, error = function(e) .ew_stop("[", label, "] ", conditionMessage(e)))
}

# Check for a populated SpatRaster with unique layer names. .ew_batch() checks
# the calibration grid here and model_predictr() checks the projection grids.
.ew_env <- function(x, label) {
  .ew_check(inherits(x, "SpatRaster"), label, " must be a terra SpatRaster.")
  .ew_check(terra::hasValues(x), label, " has no cell values. Supply a populated grid.")
  .ew_names(names(x), terra::nlyr(x), paste0(label, " layer names"))
}

# Confirm that predicts and rJava can start MaxEnt. .ew_batch() and
# model_predictr() run this once before their respective loops.
.ew_java <- function() {
  .ew_check(requireNamespace("predicts", quietly = TRUE) &&
              requireNamespace("rJava", quietly = TRUE),
            "MaxEnt needs predicts, rJava and a working Java installation.")
  .ew_context("MaxEnt startup", .ew_check(predicts::MaxEnt(silent = TRUE),
              "Java could not load MaxEnt. Check Java, rJava and the predicts installation."))
}

# Validate a whole number against the caller's minimum and return an integer.
# bg_sampler() uses this for sample size and fold_maker() for fold count,
# iterations and seed when preparing tuning inputs.
.ew_count <- function(x, label, min = 1L) {
  .ew_check(is.numeric(x) && length(x) == 1L && is.finite(x) &&
              x == floor(x) && x >= min && x <= .Machine$integer.max,
            label, " must be a whole number at least ", min, ".")
  as.integer(x)
}

# Validate one TRUE/FALSE option, such as whether bg_sampler() excludes
# presence cells or bin_maker() includes predictions equal to the threshold.
.ew_flag <- function(x, label) {
  .ew_check(is.logical(x) && length(x) == 1L && !is.na(x), label, " must be TRUE or FALSE.")
}

# Require a positive finite value for distances such as buff_maker()'s
# buffer radius and fold_maker()'s block width before sampling or tuning.
.ew_positive <- function(x, label) {
  .ew_check(is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0,
            label, " must be a positive finite number.")
}

# Return two numeric columns in x, y order, preserving the input rows.
# .ew_xy() accepts single-species tables from occs_thinner() this way.
# Cleaning helpers can allow non-finite coordinates temporarily, then remove
# those rows before assigning folds. Coordinates must already use the grid CRS.
.ew_coords <- function(x, label = "points", cols = NULL, allow_na = FALSE) {
  .ew_check(is.data.frame(x) && nrow(x) > 0L, label, " must be a non-empty coordinate data frame.")
  if (inherits(x, "sf")) .ew_stop(label, " needs a plain x, y table in the grid CRS.")
  x <- as.data.frame(x)
  if (is.null(cols)) {
    if (ncol(x) == 3L && "species" %in% names(x)) {
      .ew_check(length(unique(x$species)) == 1L && !anyNA(x$species),
                label, " contains more than one species or missing species labels.")
      x$species <- NULL
    }
    cols <- names(x)
  }
  .ew_names(cols, 2L, paste0(label, " coordinate columns"))
  .ew_check(!anyDuplicated(names(x)) && all(cols %in% names(x)), label, " needs columns ",
            paste(cols, collapse = ", "), " in x, y order.")
  x <- x[cols]
  .ew_check(all(vapply(x, is.numeric, logical(1))) && (allow_na || all(is.finite(as.matrix(x)))),
            label, " needs two numeric coordinate columns in x, y order. Clean non-finite values first.")
  x
}

# Wrap a single data frame in a list and validate any list names. This lets
# fold_maker() prepare shared or per-species inputs and get_thresh() handle
# one or several occurrence tables for the prediction layers.
.ew_list <- function(x, label) {
  if (is.data.frame(x)) x <- list(x)
  .ew_check(is.list(x) && length(x) > 0L, label, " must contain at least one data frame.")
  if (!is.null(names(x))) .ew_names(names(x), length(x), paste0(label, " names"))
  x
}

# Call fn(element, index) for each item, preserving names and adding the
# failing item's name or index to errors. bg_sampler() and fold_maker() use
# this to keep their results in the order expected by the tuning wrappers.
.ew_each <- function(x, label, fn) {
  ids <- if (is.null(names(x))) as.character(seq_along(x)) else names(x)
  out <- lapply(seq_along(x), function(i) {
    .ew_context(paste(label, ids[i]), fn(x[[i]], i))
  })
  names(out) <- names(x)
  out
}

# Read the grid's coordinate reference system (CRS) as an sf object and
# reject an undefined CRS. fold_maker() uses it to locate points before
# tuning, and calc_ranges() checks it before measuring predicted area.
.ew_crs <- function(x) {
  crs <- sf::st_crs(terra::crs(x))
  .ew_check(!is.na(crs), "Define the grid CRS before this spatial operation.")
  crs
}

# Require aligned grids before cell-by-cell operations. bg_sampler() checks
# a bias grid against the predictors and calc_pred_diff() checks two maps.
# model_predictr() checks geometry separately to report errors by scenario.
.ew_same_grid <- function(x, y, label) {
  .ew_check(terra::compareGeom(x, y, stopOnError = FALSE),
            label, " must have the same CRS, extent and resolution. Align grids explicitly.")
}

# Convert polygons to sf, check that they have geometry and a CRS, then
# transform them to the grid CRS if needed. bg_sampler() uses the result for
# sampling boundaries and plot_preds() for overlays on prediction maps.
.ew_polygon <- function(x, grid) {
  if (inherits(x, "SpatVector")) x <- sf::st_as_sf(x)
  if (inherits(x, "sfc")) x <- sf::st_sf(geometry = x)
  .ew_check(inherits(x, "sf") && nrow(x) > 0L &&
              all(as.character(sf::st_geometry_type(x)) %in% c("POLYGON", "MULTIPOLYGON")) &&
              !any(sf::st_is_empty(x)) && !is.na(sf::st_crs(x)),
            "Provide non-empty sf or SpatVector polygons with a defined CRS.")
  target <- .ew_crs(grid)
  if (sf::st_crs(x) != target) x <- sf::st_transform(x, target)
  x
}

# Keep finite coordinates with complete predictor values, preserving order.
# na_cleaner() and occs_thinner() use this before folds are assigned. Dropping
# rows later would invalidate the fold IDs passed to either test wrapper.
.ew_clean_xy <- function(x, grid, cols, label) {
  x <- .ew_coords(x, label, cols, allow_na = TRUE)
  ok <- is.finite(x[[1L]]) & is.finite(x[[2L]])
  x <- x[ok, , drop = FALSE]
  if (nrow(x)) {
    ok <- stats::complete.cases(terra::extract(grid, x, ID = FALSE))
    x <- x[ok, , drop = FALSE]
  }
  .ew_check(nrow(x) > 0L, label, " has no complete rows inside the grid. Check coordinates, CRS and NA cells.")
  rownames(x) <- NULL
  x
}

# Combine layers into one SpatRaster and assign the supplied names in order.
# bin_maker() keeps the prediction labels and do_mess() keeps scenario labels
# so their outputs can be matched to the corresponding model maps.
.ew_layers <- function(x, names_out) {
  out <- terra::rast(unname(x))
  names(out) <- names_out
  out
}
