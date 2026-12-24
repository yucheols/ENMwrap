# Internal ENMwrap helpers for test_multisp() and test_multibg().
# Start at .ew_batch() below to follow a call from either wrapper. It prepares
# one job per species or background, then calls .ew_fit() for each job.
# model_predictr() can reuse the returned models without repeating tuning.

# Choose one ENMeval row for .ew_fit(). Type 1 minimizes 10th-percentile
# omission, then AUC difference. Type 2 first keeps delta AICc <= 2, then
# minimizes omission. Both maximize validation AUC to break remaining ties.
# Held-out tests use single scores instead of fold averages. Only the metrics
# used by the rule must be finite. Exact ties warn and keep the first row.
.ew_winner <- function(tab, type, testing = FALSE) {
  .ew_choice(type, c("type1", "type2"), "type")
  keys <- if (type == "type1") c("or.10p", "auc.diff", "auc.val") else c("or.10p", "auc.val")
  if (!testing) keys <- paste0(keys, ".avg")
  required <- c(keys, if (type == "type2") "delta.AICc")
  missing <- setdiff(c("tune.args", required), names(tab))
  .ew_check(!length(missing), "ENMeval did not return ", paste(missing, collapse = ", "),
            ". Check partitions and the ENMeval version.")
  finite <- Reduce(`&`, lapply(tab[required], is.finite))
  ok <- finite
  if (type == "type2") ok <- ok & tab$delta.AICc <= 2
  .ew_check(any(ok), "No eligible ", type, " model. Need finite ",
            paste(keys, collapse = ", "),
            if (type == "type2") " and finite delta.AICc <= 2" else "",
            ". Inspect failed folds, sample size and model complexity.")
  if (any(!finite)) {
    warning("Ignoring candidates with non-finite selection metrics.", call. = FALSE)
  }
  for (k in keys) {
    x <- tab[[k]]
    target <- if (k == keys[length(keys)]) max(x[ok]) else min(x[ok])
    ok <- ok & (x == target)
  }
  first <- which(ok)[1L]
  if (sum(ok) > 1L) warning(sum(ok), " models tied. Using the first ENMeval row, ",
                             as.character(tab$tune.args[first]), ".", call. = FALSE)
  tab[first, , drop = FALSE]
}

# Retrieve exactly one result by its tuning label (e.g. "fc.LQ_rm.1").
# .ew_fit() uses the same label for the model, variable importance and, in
# full mode, the map. Factor codes can select the wrong layer after reordering.
.ew_pick <- function(x, key, label) {
  .ew_check(sum(names(x) == key, na.rm = TRUE) == 1L, "Expected one ", label,
            " with tuning key '", key, "'. Check ENMeval output names.")
  x[[key]]
}

# Check coordinates for .ew_batch(). In points mode, extract predictors once
# for the shared occurrences in test_multibg() or a shared background in
# test_multisp(). Reject incomplete rows to preserve alignment with fold IDs.
# In full and selected modes, ENMeval extracts values from the grid itself.
.ew_xy <- function(x, label, envs, extract) {
  x <- .ew_coords(x, label)
  .ew_check(!any(names(x) %in% c("pb", "grp", "cell", names(envs))),
            label, " coordinate names clash with predictors or ENMeval fields.")
  if (!extract) return(x)
  z <- terra::extract(envs, x, ID = FALSE)
  bad <- !stats::complete.cases(z)
  .ew_check(!any(bad), label, " has ", sum(bad), " row(s) outside the grid or on missing predictors. ",
            "Clean those rows before assigning folds.")
  cbind(x, z)
}

# Check one job's user-supplied fold IDs against its n occurrences and m
# background points. All-zero background IDs share those points across folds.
# .ew_batch() passes the validated vectors to .ew_fit() in input row order.
.ew_groups <- function(g, n, m) {
  .ew_check(is.list(g) && all(c("occs.grp", "bg.grp") %in% names(g)),
            "Supply user.grp with occs.grp and bg.grp for each job.")
  for (k in c("occs.grp", "bg.grp")) {
    expected <- if (k == "occs.grp") n else m
    ids <- g[[k]]
    .ew_check(is.null(dim(ids)) && length(ids) == expected, "user.grp$", k, " has ",
              length(ids), " entries. Expected ", expected, " in input row order.")
    ids <- suppressWarnings(as.numeric(as.character(ids)))
    .ew_check(all(is.finite(ids) & ids == floor(ids)), k, " needs integer fold IDs without missing values.")
    g[[k]] <- ids
  }
  ids <- sort(unique(g$occs.grp))
  .ew_check(length(ids) >= 2L && all(ids == seq_along(ids)),
            "occs.grp must use consecutive fold IDs starting at 1, with at least two folds.")
  .ew_check(all(g$bg.grp == 0) || all(g$bg.grp %in% ids),
            "bg.grp must use occurrence fold IDs, or all zeros for a shared background.")
  .ew_check(all(vapply(ids, function(k) any(g$bg.grp != k), logical(1))),
            "A fold leaves no training background points.")
  g
}

# Run ENMevaluate() once for one species/background pair. .ew_winner() selects
# the settings and .ew_pick() retrieves the matching results. In selected and
# points modes, predict the winning model here after selection. Return only
# its metrics, model, map and variable importance to .ew_batch().
.ew_fit <- function(job, envs, tune.args, partitions, settings, type, strategy, cores, quiet) {
  points <- strategy == "points"
  e <- ENMeval::ENMevaluate(
    taxon.name = job$taxon, occs = job$occs, bg = job$bg,
    envs = if (points) NULL else envs, tune.args = tune.args,
    partitions = partitions, partition.settings = settings,
    user.grp = job$groups, occs.testing = job$testing,
    doClamp = TRUE, algorithm = "maxent.jar", raster.preds = strategy == "full",
    parallel = cores > 1L, numCores = cores, quiet = quiet
  )
  row <- .ew_winner(ENMeval::eval.results(e), type, partitions == "testing")
  key <- as.character(row$tune.args)
  model <- .ew_pick(ENMeval::eval.models(e), key, "model")
  imp <- .ew_pick(ENMeval::eval.variable.importance(e), key, "variable importance table")
  if (strategy == "full") {
    pred <- .ew_pick(ENMeval::eval.predictions(e), key, "prediction layer")
  } else {
    # Replay ENMeval's full-model predictor clamp, then disable the Java clamp.
    # In raster mode the clamping reference precedes removal of incomplete rows.
    occ <- ENMeval::eval.occs(e)
    back <- ENMeval::eval.bg(e)
    ref <- if (!points && (nrow(occ) != nrow(job$occs) || nrow(back) != nrow(job$bg))) {
      terra::extract(envs, rbind(job$occs, job$bg), ID = FALSE)
    } else rbind(occ, back)[names(envs)]
    clamped <- ENMeval::clamp.vars(envs, ref)
    pred <- predicts::predict(model, clamped, args = c("outputformat=cloglog", "doclamp=false"))
  }
  if (points) {
    # Background-normalized AICc is not interchangeable with grid-normalized AICc.
    fields <- names(row) %in% c("AICc", "delta.AICc", "w.AIC")
    names(row)[fields] <- paste0(names(row)[fields], ".bg")
  }
  list(row = row, model = model, pred = pred, imp = imp)
}

# Shared entry point for both tuning wrappers. test_multisp() sets by_species
# to TRUE and pairs each species with a shared or species-specific background.
# test_multibg() sets it to FALSE and pairs one species with each background.
# Validate every job before fitting. Combine results once in input order to
# keep metrics, models, prediction layers and contributions aligned.
.ew_batch <- function(taxa, occs, envs, bg, tune.args, partitions, settings, groups, type,
                      strategy, cores, testing, quiet, by_species) {
  .ew_choice(type, c("type1", "type2"), "type")
  .ew_choice(strategy, c("full", "selected", "points"), "strategy")
  .ew_choice(partitions, c("randomkfold", "block", "checkerboard", "user", "testing", "jackknife"),
             "partitions")
  .ew_env(envs, "envs")
  .ew_check(terra::nlyr(envs) >= 2L && !any(names(envs) %in% c("pb", "grp", "cell")),
            "Use at least two predictors. Avoid reserved layer names pb, grp and cell.")
  .ew_check(strategy == "full" || !any(terra::is.factor(envs)),
            "For categorical predictors use strategy = 'full' to preserve ENMeval handling.")
  points <- strategy == "points"
  .ew_check(!points || type == "type1",
            "type2 needs grid-based AICc. Use strategy = 'full' or 'selected'.")
  .ew_check(!points || partitions != "checkerboard",
            "Checkerboard needs the environmental grid. Use strategy = 'full' or 'selected'.")
  .ew_check(is.list(tune.args) && length(tune.args) == 2L &&
              setequal(names(tune.args), c("fc", "rm")), "tune.args must contain fc and rm.")
  fc <- tune.args$fc
  rm <- tune.args$rm
  .ew_check(is.character(fc) && length(fc) && !anyNA(fc) && all(nzchar(fc)) &&
              all(grepl("^L?Q?H?P?T?$", fc)) && !anyDuplicated(fc),
            "Use distinct feature classes in LQHPT order, for example c('L', 'LQ').")
  .ew_check(is.numeric(rm) && length(rm) && all(is.finite(rm) & rm > 0) && !anyDuplicated(rm),
            "tune.args$rm must contain distinct, finite positive multipliers.")
  .ew_check(is.numeric(cores) && length(cores) == 1L && is.finite(cores) &&
              cores >= 1 && cores == floor(cores), "numCores must be a positive integer.")
  cores <- min(cores, length(fc) * length(rm))
  .ew_check(is.logical(quiet) && length(quiet) == 1L && !is.na(quiet), "quiet must be TRUE or FALSE.")
  .ew_check(is.null(settings) || is.list(settings), "partition.settings must be a list or NULL.")
  .ew_check((partitions == "testing") == !is.null(testing),
            "Supply occs.testing exactly when partitions = 'testing'.")
  # A complete fold_maker() result also carries the original coordinates.
  # Keep them for the row-order check that bare user.grp vectors cannot support.
  folds <- if (inherits(groups, "enm_folds")) groups
  if (!is.null(folds)) groups <- folds$user.grp
  .ew_check((partitions == "user") == !is.null(groups),
            "Supply user.grp exactly when partitions = 'user'.")

  inputs <- if (by_species) occs else bg
  n <- length(inputs)
  .ew_check(is.list(inputs) && !is.data.frame(inputs) && n > 0L,
            if (by_species) "occs.list" else "bg.list", " must be a non-empty list of data frames.")
  .ew_names(taxa, if (by_species) n else 1L, if (by_species) "taxon.list" else "taxon.name")
  ids <- if (by_species) taxa else if (!is.null(names(bg))) names(bg) else paste0("bg", seq_len(n))
  .ew_names(ids, n, "Job labels")
  labels <- if (by_species) ids else paste(taxa, ids, sep = " / ")
  if (is.list(groups) && all(c("occs.grp", "bg.grp") %in% names(groups))) groups <- list(groups)
  if (!is.null(groups)) .ew_check(is.list(groups) && length(groups) == n,
                                 "Expected ", n, " user.grp list(s), one per job.")
  inputs_for <- function(x, label, shared, get_values) {
    if (is.data.frame(x) && shared) return(rep(list(.ew_xy(x, label, envs, get_values)), n))
    .ew_check(is.list(x) && !is.data.frame(x) && length(x) == n, "Expected ", n, " ",
              label, " data frame(s)", if (shared) " or one shared data frame" else "", ".")
    lapply(seq_len(n), function(i) .ew_context(labels[i], .ew_xy(x[[i]], label, envs, get_values)))
  }
  # Shared inputs are validated and (in points mode) extracted once.
  occ <- inputs_for(occs, "occurrence", !by_species, points)
  back <- inputs_for(bg, "background", by_species, points)
  test <- if (!is.null(testing)) inputs_for(testing, "occs.testing", !by_species || n == 1L, points)
  jobs <- lapply(seq_len(n), function(i) .ew_context(labels[i], {
    o <- occ[[i]]
    b <- back[[i]]
    .ew_check(identical(names(o), names(b)) && (is.null(test) || identical(names(o), names(test[[i]]))),
              "Coordinate column names and order must match between occurrences, background and testing data.")
    g <- if (!is.null(groups)) .ew_groups(groups[[i]], nrow(o), nrow(b))
    if (!is.null(folds)) {
      matches <- function(x, original) {
        identical(names(x)[1:2], names(original)[1:2]) &&
          all(x[[1L]] == original[[1L]] & x[[2L]] == original[[2L]])
      }
      .ew_check(matches(o, folds$occs.folds[[i]]) && matches(b, folds$bg.folds[[i]]),
                "Coordinates or row order changed after fold_maker. Rebuild the folds for these inputs.")
    }
    cells <- terra::cellFromXY(envs, as.matrix(o[, 1:2]))
    keep <- !duplicated(cells) & !is.na(cells)
    .ew_check(sum(keep) >= 2L, "Fewer than two distinct occurrence cells inside envs. Check coordinates and CRS.")
    if (!is.null(g)) {
      .ew_check(!anyNA(cells) && all(g$occs.grp == g$occs.grp[match(cells, cells)]),
                "Occurrences outside the grid or duplicate cells assigned to different folds. Clean before folding.")
      if (!points) {
        z <- terra::extract(envs, rbind(o, b), ID = FALSE)
        .ew_check(all(stats::complete.cases(z)), "Missing predictor values. Clean points before assigning user folds.")
      }
    }
    if (partitions == "randomkfold") {
      k <- if (is.null(settings)) 5L else settings$kfolds
      .ew_check(is.numeric(k) && length(k) == 1L && is.finite(k) && k == floor(k) &&
                  k >= 2L && k <= sum(keep), "kfolds must be between 2 and ", sum(keep),
                " distinct occurrence cells.")
    }
    # ENMeval removes duplicate occurrence cells in grid mode only.
    if (points && !all(keep)) {
      o <- o[keep, , drop = FALSE]
      if (!is.null(g)) g$occs.grp <- g$occs.grp[keep]
    }
    list(taxon = if (by_species) taxa[i] else taxa, occs = o, bg = b, groups = g, testing = test[[i]])
  }))
  .ew_check(requireNamespace("ENMeval", quietly = TRUE), "Cannot load ENMeval. Install ENMeval with its required packages before tuning.")
  .ew_java()
  # Jobs run in sequence. numCores controls work within each ENMeval call.
  result <- lapply(seq_len(n), function(i) {
    if (!quiet) message("[", i, "/", n, "] ", labels[i])
    .ew_context(labels[i], .ew_fit(jobs[[i]], envs, tune.args, partitions, settings,
                                   type, strategy, cores, quiet))
  })
  pull <- function(key) stats::setNames(lapply(result, `[[`, key), ids)
  metrics <- do.call(rbind, unname(pull("row")))
  rownames(metrics) <- NULL
  metrics[[if (by_species) "species" else "background"]] <- ids
  preds <- terra::rast(unname(pull("pred")))
  names(preds) <- ids
  out <- list(metrics = metrics, models = pull("model"), preds = preds, contrib = pull("imp"))
  if (by_species) out$taxon.list <- taxa
  out
}
