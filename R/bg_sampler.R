# A sparse mask or weighted surface can require inspecting the whole grid.
# Keep the n smallest exponential race times across successive row blocks.
# This samples without replacement, using at most one block plus n candidates.
.ew_weighted_cells <- function(x, n, excluded, bias) {
  # Read roughly 250,000 cells at a time, always taking whole rows.
  # Close the raster even if validation fails partway through.
  rows <- max(1L, floor(250000 / ncol(x)))
  cells <- keys <- numeric()
  area <- !bias && terra::is.lonlat(x)
  terra::readStart(x)
  on.exit(terra::readStop(x))
  for (start in seq.int(1L, nrow(x), by = rows)) {
    nr <- min(rows, nrow(x) - start + 1)
    v <- terra::readValues(x, row = start, nrows = nr, mat = FALSE)
    if (bias) .ew_check(!any(v < 0 | is.infinite(v), na.rm = TRUE),
                        "Bias weights must be finite and nonnegative, or NA.")

    # The mask uses positive values for eligible cells. Convert block positions
    # to grid cell numbers before checking occurrence exclusions.
    valid <- which(!is.na(v) & v > 0)
    offset <- (start - 1) * ncol(x)
    if (length(excluded)) valid <- valid[!((valid + offset) %in% excluded)]
    if (!length(valid)) next

    # Use the supplied bias directly. For an unweighted geographic grid,
    # approximate relative cell area with the cosine of latitude.
    weight <- if (bias) v[valid] else if (area) {
      lat <- terra::yFromRow(x, start + (valid - 1) %/% ncol(x))
      abs(cos(lat * pi / 180))
    } else 1

    # Larger weights favour smaller scores. Working in logs avoids dividing by
    # tiny weights. Keep the n smallest scores across all blocks read so far.
    score <- log(stats::rexp(length(valid))) - log(weight)
    keys <- c(keys, score)
    cells <- c(cells, offset + valid)
    keep <- order(keys, method = "radix")[seq_len(min(n, length(keys)))]
    keys <- keys[keep]
    cells <- cells[keep]
  }
  .ew_check(length(cells) == n, "Requested ", n, " background cells, but only ", length(cells),
            " eligible cells remain after masking and exclusions.")
  cells
}

.ew_draw <- function(grid, n, excluded = numeric(), bias = FALSE) {
  excluded <- unique(excluded[!is.na(excluded)])
  .ew_check(n <= terra::ncell(grid), "Requested more background points than cells in the grid.")

  # Allow one extra draw per excluded cell so removing presences can still
  # leave n distinct background cells.
  if (!bias && n + length(excluded) < terra::ncell(grid)) {
    # Most grids are dense. Try a small random sample before a full scan.
    draw <- terra::spatSample(grid, size = n + length(excluded), na.rm = TRUE,
                              cells = TRUE, values = FALSE, warn = FALSE, replace = FALSE)
    ids <- unique(as.numeric(draw[, 1L]))
    ids <- ids[!is.na(ids) & !ids %in% excluded]
    if (length(ids) >= n) return(ids[seq_len(n)])
  }

  # Scan all cells for weighted draws or if the first draw fell short.
  .ew_weighted_cells(grid, n, excluded, bias)
}

.ew_mask <- function(x) {
  # Mark a cell with 1 only where every predictor is available. NA cells drop
  # out of background sampling, unit checks and MESS maps.
  if (terra::nlyr(x) == 1L) return(terra::ifel(is.na(x), NA, 1))
  terra::ifel(terra::app(is.na(x), "sum") == 0, 1, NA)
}

#' Sample distinct valid background cells
#'
#' @param envs Environmental SpatRaster. Each selected cell must have values
#'   for all predictors.
#' @param n Number of cells per sample, without replacement.
#' @param occs_list One coordinate table per job or a single table.
#' @param buffer_list Polygons from [buff_maker()] for the buffer method.
#' @param bias.grid Single layer of nonnegative relative sampling weights.
#' @param excludep Exclude occupied cells whenever occurrences are supplied.
#' @param method One of random, buffer and bias.grid. The first two account
#'   for latitude on geographic grids. Bias sampling uses the supplied weights.
#' @return A list of two-column coordinate tables in occurrence order.
#'   Without occurrences, bias.grid returns one shared data frame named
#'   long and lat. Rename these columns to match custom coordinate names.
#' @export
bg_sampler <- function(envs, n, occs_list = NULL, buffer_list = NULL,
                       bias.grid = NULL, excludep = TRUE, method = "random") {
  .ew_env(envs, "envs")
  n <- .ew_count(n, "n")
  .ew_flag(excludep, "excludep")
  .ew_choice(method, c("random", "buffer", "bias.grid"), "method")

  # A bias grid alone produces one shared table. Otherwise each occurrence set
  # gets its own background sample.
  bias <- method == "bias.grid"
  shared <- bias && is.null(occs_list)
  if (!shared) .ew_check(!is.null(occs_list), "Supply occs_list for random or buffer sampling.")
  sets <- if (shared) list(NULL) else .ew_list(occs_list, "occs_list")

  # Buffers pair with sets by position. A shared bias layer must line up cell
  # for cell with the predictors.
  if (method == "buffer") {
    .ew_check(is.list(buffer_list) && !is.data.frame(buffer_list) &&
                length(buffer_list) == length(sets), "Supply one buffer in buffer_list per occurrence table.")
  }
  if (bias) {
    .ew_env(bias.grid, "bias.grid")
    .ew_check(terra::nlyr(bias.grid) == 1L, "bias.grid must have exactly one layer.")
    .ew_same_grid(envs, bias.grid, "envs and bias.grid")
  }

  # Compute coverage once and restrict any sampling weights to that area.
  mask <- .ew_mask(envs)
  if (bias) mask <- terra::mask(bias.grid, mask)

  # Apply exclusions and buffer boundaries separately for each set so the next
  # sample starts from the same coverage mask.
  out <- .ew_each(sets, "background", function(d, i) {
    xy <- if (!shared) .ew_coords(d)
    excluded <- if (!shared && excludep) terra::cellFromXY(mask, as.matrix(xy))
    grid <- mask
    if (method == "buffer") {
      polygon <- terra::vect(.ew_polygon(buffer_list[[i]], envs))
      grid <- terra::mask(mask, polygon, touches = FALSE)
    }

    # Return cell centres with coordinate names that match the occurrences.
    cells <- .ew_draw(grid, n, excluded, bias)
    pts <- as.data.frame(terra::xyFromCell(grid, cells))
    names(pts) <- if (shared) c("long", "lat") else names(xy)
    pts
  })
  if (shared) out[[1L]] else out
}
