source("fixtures.Rinc")

# Prepare two species on a projected grid and sample a background for each.
d <- fixture()
r <- d$r
spp <- c("Taxon A", "Taxon B")
raw <- make_occs_list(d$raw, spp, "long", "lat")
clean <- na_cleaner(raw, r, "long", "lat", drop = FALSE)
thin <- occs_thinner(clean, r, "long", "lat")
bg <- bg_sampler(r, 300, thin)

# If automap is installed, check the estimated widths and reject a conflicting
# coordinate system.
if (requireNamespace("automap", quietly = TRUE)) {
  bs <- block_size(bg, r, 150L, crs = 3857)
  stopifnot(length(bs) == 2L, all(is.finite(unlist(bs))), all(unlist(bs) > 0))
  expect_error(block_size(bg, r, 100, 4326), "match")
}

# Compare blockCV assignments with the vectors passed to ENMeval. Changing row
# order after fold creation must invalidate the match.
have_blocks <- requireNamespace("blockCV", quietly = TRUE)
if (have_blocks) {
  folds <- fold_maker(thin, bg, r, k = 3L, block.size = 45000, iteration = 10L)
  for (i in 1:2) {
    stopifnot(identical(folds[[1]][[i]]$fold_id, folds$user.grp[[i]]$occs.grp),
              identical(folds[[2]][[i]]$fold_id, folds$user.grp[[i]]$bg.grp),
              identical(folds$occs.folds[[i]]$long, thin[[i]]$long),
              identical(folds$bg.folds[[i]]$lat, bg[[i]]$lat))
  }
  expect_error(fold_maker(clean, bg, r, 3L, 45000), "Repeated occurrence")
  expect_error(fold_maker(thin, bg, r, 3L, c(1, 2, 3)), "one per job")
  reordered <- thin
  reordered[[1]] <- thin[[1]][90:1, ]
  expect_error(test_multisp(spp, reordered, r, bg, list(fc = "L", rm = 1),
                            "user", user.grp = folds, type = "type1"), "row order changed")
}

# Detect the optional modelling tools. Strict runs require the whole workflow
# to run in a library free of the listed legacy packages.
have_backend <- requireNamespace("ENMeval", quietly = TRUE) &&
  requireNamespace("rJava", quietly = TRUE) && isTRUE(tryCatch(predicts::MaxEnt(silent = TRUE),
                                                              error = function(e) FALSE))
strict <- identical(Sys.getenv("ENMWRAP_STRICT"), "true")
if (strict) {
  stopifnot(have_blocks, have_backend, requireNamespace("automap", quietly = TRUE))
  legacy <- c("raster","rgdal","dismo","rasterVis","ecospat","SDMtune","ENMTools")
  stopifnot(!length(find.package(legacy, quiet = TRUE)))
}
if (have_blocks && have_backend) {
  # Run species tuning with point extracts, then carry the species labels
  # through thresholding and range estimation.
  grid <- list(fc = c("L","LQ"), rm = 1)
  sp <- test_multisp(spp, thin, r, bg, grid, "user", user.grp = folds, type = "type1",
                     strategy = "points", quiet = TRUE)
  stopifnot(identical(names(sp$preds), spp), identical(sp$taxon.list, spp),
            identical(sp$metrics$species, spp), "delta.AICc.bg" %in% names(sp$metrics))
  th <- get_thresh(sp$preds, thin, "p10")
  bin <- bin_maker(sp$preds, th)
  km <- calc_ranges(bin, numeric.only = TRUE, method = "sum")
  stopifnot(all(is.finite(km)), all(km > 0), identical(names(km), spp))

  # Hold one species fixed and vary the backgrounds. Check the grid-based AICc
  # rule for type2 and reuse one occurrence table for both thresholds.
  two <- list(local = bg[[1]], regional = bg[[2]])
  gf <- fold_maker(thin[[1]], two, r, 3, 45000, iteration = 10)
  fit <- test_multibg(spp[1], thin[[1]], r, two, grid, "user", user.grp = gf$user.grp,
                      type = "type2", strategy = "selected", quiet = TRUE)
  stopifnot(identical(names(fit$preds), names(two)), length(fit$models) == 2L,
            all(fit$metrics$delta.AICc <= 2))
  mtp <- get_thresh(fit$preds, thin[1])
  stopifnot(identical(names(mtp), names(two)), terra::nlyr(bin_maker(fit$preds, mtp)) == 2L)
  expect_error(test_multibg(spp[1], thin[[1]], r, two, grid, "block",
                            type = "type2", strategy = "points"), "grid-based AICc")

  # Both projection modes should agree for the same model and grid, even when
  # the predictor layers are reordered.
  maps <- model_predictr(sp$models, r, spp, "multi2single")
  scenarios <- model_predictr(sp$models[[1]], list(r, r[[2:1]]), c("base","again"), "single2multi")
  near(terra::values(maps[[1]]), terra::values(scenarios[[1]]))
  near(terra::values(scenarios[[1]]), terra::values(scenarios[[2]]))
  expect_error(model_predictr(sp$models, r[[1]], spp, "multi2single"), "Missing predictor")

  # Check the response table and build the plots to catch missing columns or
  # incompatible layer mappings.
  resp <- resp_data_pull(spp[1], sp$models[[1]], names(r), nsteps = 5L)
  stopifnot(all(c("x","y","var","Species") %in% names(resp)),
            identical(unique(resp$var), names(r)), all(is.finite(resp$y)))
  invisible(ggplot2::ggplotGrob(plot_response(resp)))
  invisible(ggplot2::ggplotGrob(plot_preds(maps)))
  if (strict) stopifnot(!any(legacy %in% loadedNamespaces()))
  cat("Integrated spatial folds, species, backgrounds, thresholds, projections and response curves passed.\n")
} else {
  message("The MaxEnt integration test needs blockCV, ENMeval, rJava and a compatible JVM.")
}
