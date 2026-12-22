.ew_stop <- function(...) stop(paste0(...), call. = FALSE)
.ew_check <- function(ok, ...) if (!isTRUE(ok)) .ew_stop(...)
.ew_choice <- function(x, choices, label) {
  .ew_check(is.character(x) && length(x) == 1L && x %in% choices,
            label, " must be one of ", paste(choices, collapse = ", "), ".")
}
.ew_names <- function(x, n, label) {
  .ew_check(is.character(x) && length(x) == n && !anyNA(x) &&
              all(nzchar(trimws(x))) && !anyDuplicated(x),
            label, " must contain ", n, " unique, non-empty name(s).")
}
.ew_context <- function(label, code) {
  tryCatch(code, error = function(e) .ew_stop("[", label, "] ", conditionMessage(e)))
}
.ew_env <- function(x, label) {
  .ew_check(inherits(x, "SpatRaster"), label, " must be a terra SpatRaster.")
  .ew_check(terra::hasValues(x), label, " has no cell values. Supply a populated grid.")
  .ew_names(names(x), terra::nlyr(x), paste0(label, " layer names"))
}
.ew_java <- function() {
  .ew_check(requireNamespace("predicts", quietly = TRUE) &&
              requireNamespace("rJava", quietly = TRUE),
            "MaxEnt needs predicts, rJava and a working Java installation.")
  .ew_context("MaxEnt startup", .ew_check(predicts::MaxEnt(silent = TRUE),
              "Java could not load MaxEnt. Check Java, rJava and the predicts installation."))
}

.ew_count <- function(x, label, min = 1L) {
  .ew_check(is.numeric(x) && length(x) == 1L && is.finite(x) &&
              x == floor(x) && x >= min && x <= .Machine$integer.max,
            label, " must be a whole number at least ", min, ".")
  as.integer(x)
}

.ew_flag <- function(x, label) {
  .ew_check(is.logical(x) && length(x) == 1L && !is.na(x), label, " must be TRUE or FALSE.")
}

.ew_positive <- function(x, label) {
  .ew_check(is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0,
            label, " must be a positive finite number.")
}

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

.ew_list <- function(x, label) {
  if (is.data.frame(x)) x <- list(x)
  .ew_check(is.list(x) && length(x) > 0L, label, " must contain at least one data frame.")
  if (!is.null(names(x))) .ew_names(names(x), length(x), paste0(label, " names"))
  x
}

.ew_each <- function(x, label, fn) {
  ids <- if (is.null(names(x))) as.character(seq_along(x)) else names(x)
  out <- lapply(seq_along(x), function(i) {
    .ew_context(paste(label, ids[i]), fn(x[[i]], i))
  })
  names(out) <- names(x)
  out
}

.ew_crs <- function(x) {
  crs <- sf::st_crs(terra::crs(x))
  .ew_check(!is.na(crs), "Define the grid CRS before this spatial operation.")
  crs
}

.ew_same_grid <- function(x, y, label) {
  .ew_check(terra::compareGeom(x, y, stopOnError = FALSE),
            label, " must have the same CRS, extent and resolution. Align grids explicitly.")
}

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

.ew_layers <- function(x, names_out) {
  out <- terra::rast(unname(x))
  names(out) <- names_out
  out
}
