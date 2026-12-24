#' Assign spatial folds without changing point order
#'
#' @param occs A common occurrence table or one per species.
#' @param bg.list Background tables. A single data frame can be shared across species.
#' @param envs Populated SpatRaster with the CRS of the point tables.
#' @param k Number of spatial folds.
#' @param block.size One block width in metres or one per pair of tables.
#' @param seed Random seed passed to blockCV.
#' @param iteration Number of fold-balancing attempts.
#' @return A list with occs.folds and bg.folds as its first two entries, followed
#'   by user.grp. Pass the whole result or its user.grp entry to [test_multibg()]
#'   or [test_multisp()] with partitions set to user.
#' @export
fold_maker <- function(occs, bg.list, envs, k, block.size, seed = 333L, iteration = 100L) {
  .ew_env(envs, "envs")

  # Block widths are in metres. Check the grid units and the settings for
  # blockCV's repeated random assignments.
  target <- .ew_crs(envs)
  .ew_check(terra::is.lonlat(envs) || target$units_gdal %in% c("metre", "meter", "m"),
            "Use a geographic CRS or a projected CRS measured in metres.")
  k <- .ew_count(k, "k", 2L)
  iteration <- .ew_count(iteration, "iteration")
  seed <- .ew_count(seed, "seed", 0L)
  .ew_check(requireNamespace("blockCV", quietly = TRUE), "Install blockCV to construct spatial folds.")

  # Match occurrence tables, backgrounds and block widths by position. A single
  # value in any of these inputs applies to every job.
  o <- .ew_list(occs, "occs")
  b <- .ew_list(bg.list, "bg.list")
  n <- max(length(o), length(b))
  sizes <- unlist(block.size, use.names = FALSE)
  .ew_check(length(o) %in% c(1L, n) && length(b) %in% c(1L, n) &&
              length(sizes) %in% c(1L, n), "Supply a single table or size, or one per job.")
  labels <- if (length(o) == n && !is.null(names(o))) names(o) else names(b)
  if (length(labels) != n) labels <- NULL

  # Validate shared tables only once. Dropping a point here would shift the
  # fold IDs relative to the rows passed to the tuning wrappers.
  prepare <- function(d, i) {
    xy <- .ew_coords(d)
    z <- terra::extract(envs, xy, ID = FALSE)
    .ew_check(all(stats::complete.cases(z)),
              "Points intersect missing predictors. Run na_cleaner before building folds.")
    xy
  }
  o <- .ew_each(o, "occurrences", prepare)
  b <- .ew_each(b, "background", prepare)
  jobs <- as.list(seq_len(n))
  names(jobs) <- labels

  # Select the inputs for each job and check that occurrences have already been
  # thinned to one per grid cell.
  runs <- .ew_each(jobs, "folds", function(dummy, i) {
    occ <- o[[if (length(o) == 1L) 1L else i]]
    bg <- b[[if (length(b) == 1L) 1L else i]]
    width <- sizes[if (length(sizes) == 1L) 1L else i]
    .ew_positive(width, "block.size")
    .ew_check(identical(names(occ), names(bg)), "Occurrence and background coordinate columns must match.")
    .ew_check(nrow(occ) >= k, "Fewer occurrences than folds. Reduce k.")
    .ew_check(!anyDuplicated(terra::cellFromXY(envs, as.matrix(occ))),
              "Repeated occurrence cells. Use occs_thinner before assigning spatial folds.")

    # Stack occurrences first and mark their rows. Assign both groups to the
    # same spatial blocks so a block stays in one fold.
    xy <- rbind(occ, bg)
    names(xy) <- c("x", "y")
    xy$occ <- as.integer(seq_len(nrow(xy)) <= nrow(occ))
    pts <- sf::st_as_sf(xy, coords = c("x", "y"), crs = target)

    # Let blockCV try random allocations of hexagonal blocks using the supplied
    # seed and iteration count.
    fit <- blockCV::cv_spatial(x = pts, column = "occ", r = envs, k = k, size = width,
                               selection = "random", iteration = iteration, seed = seed,
                               hexagon = TRUE, flat_top = FALSE, biomod2 = FALSE,
                               progress = FALSE, plot = FALSE, report = FALSE)

    # Require a fold ID for every point and at least one occurrence per fold.
    ids <- as.integer(fit$folds_ids)
    .ew_check(length(ids) == nrow(xy) && !anyNA(ids) &&
                setequal(ids[xy$occ == 1L], seq_len(k)),
              "At least one fold lacks occurrences or some points were unassigned. Adjust k or block.size.")

    # Split the assignments back into ENMeval's two vectors in input order.
    g <- .ew_groups(list(occs.grp = ids[xy$occ == 1L], bg.grp = ids[xy$occ == 0L]),
                    nrow(occ), nrow(bg))
    list(occ = data.frame(occ, occ = 1L, fold_id = g$occs.grp, check.names = FALSE),
         bg = data.frame(bg, occ = 0L, fold_id = g$bg.grp, check.names = FALSE), groups = g)
  })

  # Keep the coordinates alongside user.grp. When given this whole object,
  # .ew_batch() can detect reordered or replaced points before tuning.
  structure(list(occs.folds = lapply(runs, `[[`, "occ"),
                 bg.folds = lapply(runs, `[[`, "bg"),
                 user.grp = lapply(runs, `[[`, "groups")), class = c("enm_folds", "list"))
}
