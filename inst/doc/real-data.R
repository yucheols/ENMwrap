## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 7, fig.height = 4,
                      dpi = 120, out.width = "100%", message = FALSE)
can_fit <- requireNamespace("ENMeval", quietly = TRUE) &&
  requireNamespace("rJava", quietly = TRUE) &&
  isTRUE(tryCatch(predicts::MaxEnt(silent = TRUE), error = function(e) FALSE))

## ----load-data----------------------------------------------------------------
library(ENMwrap)
data(example_occs, example_envs, example_bg, example_folds,
     package = "ENMwrap")

taxa <- names(example_occs)
vapply(example_occs, nrow, integer(1))
vapply(example_bg, nrow, integer(1))
names(example_envs)
head(example_occs[[1]], 3)

## ----climate-at-sites---------------------------------------------------------
head(terra::extract(example_envs, example_occs[[1]], ID = FALSE), 3)

## ----folds--------------------------------------------------------------------
folds <- example_folds
vapply(folds$multisp$user.grp, function(g) {
  tabulate(g$occs.grp, nbins = 3)
}, integer(3))

## ----occurrence-map, fig.alt="Recorded sloth and wild potato sites colored by validation fold."----
land <- as.data.frame(example_envs[[1]], xy = TRUE, na.rm = TRUE)
sites <- do.call(rbind, folds$multisp$occs.folds)
sites$taxon <- rep(taxa, vapply(example_occs, nrow, integer(1)))
ggplot2::ggplot() +
  ggplot2::geom_raster(data = land, ggplot2::aes(x, y), fill = "#e2e8e5") +
  ggplot2::geom_point(data = sites,
    ggplot2::aes(long, lat, colour = factor(fold_id)), size = 1.4) +
  ggplot2::facet_wrap(~taxon, ncol = 2) +
  ggplot2::scale_colour_manual(values = c("#04685d", "#b54c19", "#493b85")) +
  ggplot2::coord_fixed() +
  ggplot2::labs(x = "Longitude", y = "Latitude", colour = "Fold") +
  ggplot2::theme_minimal(base_size = 11) +
  ggplot2::theme(legend.position = "bottom", panel.grid = ggplot2::element_blank())

## ----settings-----------------------------------------------------------------
tuning <- list(fc = c("L", "LQ"), rm = c(1, 2))
fields <- c("fc", "rm", "auc.val.avg", "or.10p.avg", "delta.AICc")

## ----two-species, eval=can_fit------------------------------------------------
set.seed(12301)
species_fit <- test_multisp(
  taxon.list = taxa, occs.list = example_occs, envs = example_envs,
  bg = example_bg$A, tune.args = tuning,
  partitions = "user", user.grp = folds$multisp,
  type = "type2", strategy = "full", numCores = 1, quiet = TRUE
)
species_fit$metrics[c("species", fields)]

## ----two-backgrounds, eval=can_fit--------------------------------------------
set.seed(12301)
bg_fit <- test_multibg(
  taxon.name = taxa[1], occs = example_occs[[1]], envs = example_envs,
  bg.list = example_bg, tune.args = tuning,
  partitions = "user", user.grp = folds$multibg,
  type = "type1", strategy = "full", numCores = 1, quiet = TRUE
)
bg_fit$metrics[c("background", fields)]
change <- abs(bg_fit$preds[[1]] - bg_fit$preds[[2]])
terra::global(change, c("mean", "max"), na.rm = TRUE)

## ----projection-grid----------------------------------------------------------
wide <- terra::rast(system.file("extdata", "americas.tif",
                                package = "ENMwrap", mustWork = TRUE))
stopifnot(identical(names(wide), names(example_envs)))
latitude <- terra::init(wide[[1]], "y")
tropics <- terra::mask(wide, terra::ifel(abs(latitude) <= 23.5, 1, NA))

## ----predictions, eval=can_fit, fig.alt="MaxEnt suitability for sloth and wild potato projected onto the wider Americas grid."----
projected <- model_predictr(species_fit$models, wide, taxa, "multi2single")
sloth_maps <- model_predictr(species_fit$models[[1]], list(wide, tropics),
                             c("Full", "Tropics"), "single2multi")
stopifnot(terra::nlyr(projected) == 2L, terra::nlyr(sloth_maps) == 2L)
plot_preds(projected, ncol = 2,
           colors = c("#24284d", "#26618c", "#168d88", "#87ce69", "#ffe577"))

## ----thresholds, eval=can_fit-------------------------------------------------
cuts <- get_thresh(species_fit$preds, example_occs, type = "p10")
binary <- bin_maker(projected, cuts)
calc_ranges(binary, method = "sum", numeric.only = TRUE)

## ----benchmark, eval=FALSE----------------------------------------------------
# folds <- example_folds$benchmark

