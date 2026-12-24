# A complete, reproducible example. No occurrence or climate files are needed.
library(ENMwrap)
set.seed(830)

# Simulate two continuous predictors on a projected grid. The coordinate
# columns hold metres here, despite their long and lat labels.
envs <- terra::rast(nrows = 40, ncols = 60, nlyrs = 2, xmin = 300000, xmax = 600000,
                    ymin = 100000, ymax = 400000, crs = "EPSG:3857")
xy <- as.data.frame(terra::xyFromCell(envs, seq_len(terra::ncell(envs))))
names(xy) <- c("long", "lat")
temperature <- 12 + 5 * sin(xy$long / 50000) + rnorm(nrow(xy))
moisture <- 90 + 40 * cos(xy$lat / 30000) + rnorm(nrow(xy), sd = 3)
terra::values(envs) <- cbind(temperature, moisture)
names(envs) <- c("temperature", "moisture")

# Favour warmer cells for the first species and wetter cells for the second.
species <- c("Example A", "Example B")
sample_sites <- function(label, probability) {
  cells <- sample.int(nrow(xy), 80L, prob = probability)
  data.frame(species = label, xy[cells, ])
}
records <- rbind(sample_sites(species[1L], temperature^2), sample_sites(species[2L], moisture^2))

# Clean and thin each species before sampling its background. Keep this row
# order once the spatial folds have been assigned.
raw <- make_occs_list(records, species, "long", "lat")
clean <- na_cleaner(raw, envs, "long", "lat", drop = FALSE)
sites <- occs_thinner(clean, envs, "long", "lat")
background <- bg_sampler(envs, 300, sites, method = "random")
# This synthetic example uses a fixed 45 km width. Review block_size() estimates
# and the spatial distribution of validation points before choosing a width on real data.
folds <- fold_maker(sites, background, envs, k = 3L, block.size = 45000, iteration = 25)

# Compare linear and linear-plus-quadratic features for each species. Pass the
# whole fold object so test_multisp() can check row alignment.
grid <- list(fc = c("L", "LQ"), rm = 1)
fit <- test_multisp(species, sites, envs, background, grid, "user", user.grp = folds,
                    type = "type1", strategy = "points", quiet = TRUE)
print(fit$metrics)
# Fit two different backgrounds for one species, preserving the occurrence folds.
alternatives <- list(regional = background[[1L]],
                     buffered = bg_sampler(envs, 300, sites[1], buff_maker(sites[1], envs, 35000),
                                           method = "buffer")[[1L]])

# Keep the occurrence assignments fixed and use group zero to share each
# alternative's background points across its folds.
groups <- lapply(alternatives, function(b) {
  list(occs.grp = folds$user.grp[[1L]]$occs.grp, bg.grp = integer(nrow(b)))
})
comparison <- test_multibg(species[1L], sites[[1L]], envs, alternatives, grid, "user",
                           user.grp = groups, type = "type2", strategy = "selected", quiet = TRUE)
print(comparison$metrics)
# Transfer the thresholds learned at calibration locations to a warmer scenario.
future <- c(envs[[1L]] + 2, envs[[2L]])
names(future) <- names(envs)

# Project both fitted species models onto the warmer grid, then compare both
# climates using just the first model.
future_maps <- model_predictr(fit$models, future, species, "multi2single")
scenarios <- model_predictr(fit$models[[1]], list(envs, future),
                             c("calibration", "warmer"), "single2multi")

# Estimate cutoffs on the calibration predictions and apply them to the warmer
# maps before summing the area of suitable cells.
cutoffs <- get_thresh(fit$preds, sites, "p10")
binary <- bin_maker(future_maps, cutoffs)
area_km2 <- calc_ranges(binary, method = "sum", numeric.only = TRUE)
print(area_km2)

# Compare future conditions with the first species' observed climate using
# MESS, then plot the maps and that species' response curves.
similarity <- do_mess(list(future), "warmer", envs, sites[[1L]])
map_plot <- plot_preds(future_maps)
responses <- resp_data_pull(species[1L], fit$models[[1L]], names(envs), nsteps = 10L)
curve_plot <- plot_response(responses)
if (interactive()) {
  print(map_plot)
  print(curve_plot)
}
