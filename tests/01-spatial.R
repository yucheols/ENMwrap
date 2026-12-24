source("fixtures.Rinc")
d <- fixture(TRUE)
r <- d$r

# Request the species in reverse order. Check which rows disappear during
# cleaning and which survive until cell thinning.
spp <- c("Taxon B", "Taxon A")
occ <- make_occs_list(d$raw, spp, "long", "lat")
stopifnot(identical(names(occ), spp), identical(unname(vapply(occ, nrow, integer(1))), c(91L,92L)))
clean <- na_cleaner(occ, r, "long", "lat", drop = FALSE)
stopifnot(nrow(clean[[1]]) == 90L, nrow(clean[[2]]) == 91L,
          is.data.frame(na_cleaner(occ[1], r, "long", "lat")))
thin <- occs_thinner(clean, r, "long", "lat")
stopifnot(all(vapply(thin, nrow, integer(1)) == 90L), identical(names(thin), spp))

# Check that the buffers and the bias surface line up with the source grid.
buffers <- buff_maker(thin, r, 30000)
stopifnot(inherits(buffers[[1]], "sf"), sf::st_crs(buffers[[1]]) == sf::st_crs(4326))
bias <- get_bias_grid(thin[[1]], r, buffers[[1]])
stopifnot(terra::compareGeom(bias, r))
# Verify all corners and axis directions on an asymmetric grid independently.
allxy <- thin[[1]][c("long","lat")]
surface <- get_bias_grid(allxy, r)
expected <- MASS::kde2d(allxy$long, allxy$lat, n = c(ncol(r), nrow(r)),
                        lims = c(range(d$coords$long), range(d$coords$lat)))
near(terra::as.matrix(surface, wide = TRUE), t(expected$z[, nrow(r):1]))

# All sampling methods must return unique, complete cells outside the species'
# occupied cells. Buffered draws must also stay inside the polygon.
for (m in c("random","buffer","bias.grid")) {
  bg <- bg_sampler(r, 70, thin, buffers, bias, method = m)
  for (i in seq_along(thin)) {
    x <- bg[[i]]
    dots <- as.matrix(thin[[i]][c("long","lat")])
    stopifnot(nrow(x) == 70L, !anyDuplicated(x), all(complete.cases(terra::extract(r, x))),
              !any(terra::cellFromXY(r, as.matrix(x)) %in% terra::cellFromXY(r, dots)))
    if (m == "buffer") {
      inside <- terra::extract(terra::mask(r[[1]], terra::vect(buffers[[i]]), touches = FALSE), x)
      stopifnot(all(complete.cases(inside)))
    }
  }
}

# A bias grid can supply a shared table. Give just one cell positive weight to
# make both the expected draw and the sample size limit deterministic.
stopifnot(is.data.frame(bg_sampler(r, 10, bias.grid = bias, method = "bias.grid")))
one <- terra::setValues(terra::rast(r[[1]]), c(0, 1, rep(0, terra::ncell(r) - 2L)))
near(as.matrix(bg_sampler(r, 1, bias.grid = one, method = "bias.grid")), as.matrix(d$coords[2, ]))
expect_error(bg_sampler(r, 2, bias.grid = one, method = "bias.grid"), "only 1 eligible")
expect_error(bg_sampler(r, 2, bias.grid = -one, method = "bias.grid"), "nonnegative")
expect_error(bg_sampler(r, 2, thin, list(), method = "buffer"), "one buffer")
expect_error(na_cleaner(d$coords[1, ], r, "long", "lat"), "no complete rows")
expect_error(make_occs_list(d$raw, "No taxon", "long", "lat"), "No records")

# Compare the long table with values extracted directly at the same sites.
vals <- box_data(spp[1], r, thin[[1]])
stopifnot(nrow(vals) == 180L, identical(unique(vals$var), names(r)))
near(vals$val, unlist(terra::extract(r, allxy, ID = FALSE), use.names = FALSE))

# Reverse the predictor order to check that unit_check() and do_mess() match
# layers by name. The MESS mask should still hide incomplete cells.
u <- unit_check(r, r[[2:1]], 100)
near(u$ref.max, u$proj.max)
stopifnot(identical(u$var.name, names(r)))
mess <- do_mess(list(r, r[[2:1]]), c("base","reordered"), r, thin[[1]])
near(terra::values(mess[[1]]), terra::values(mess[[2]]))
stopifnot(is.na(terra::values(mess)[1,1]))
expect_error(do_mess(list(r[[1]]), "bad", r, thin[[1]]), "same continuous predictors")
single <- do_mess(r[[1]], "one", r[[1]], thin[[1]])
stopifnot(terra::nlyr(single) == 1L)

# Use known ranks to test p10 on both sides of the ten-record cutoff.
# Also check minimum presence thresholds and missing predictions.
small <- terra::rast(nrows = 3L, ncols = 4L, xmin = 120, xmax = 124, ymin = 30, ymax = 33,
                     crs = "EPSG:4326")
terra::values(small) <- c(1:10 / 10, NA, 0)
names(small) <- "current"
pred <- c(small, small)
names(pred) <- c("current","future")
xy <- as.data.frame(terra::xyFromCell(small, seq_len(11L)))
th <- get_thresh(pred, xy, "p10")
near(unlist(th), c(0.2,0.2))
near(unlist(get_thresh(small, xy[1:3, ], "p10")), 0.2)
near(unlist(get_thresh(small, xy[1, ], "p10")), 0.1)
near(unlist(get_thresh(pred, list(xy,xy[-1, ]),"mtp")), c(0.1,0.2))
expect_error(get_thresh(small, xy[11, ], "mtp"), "No finite")

# Test values exactly at the cutoff under both inclusion rules.
bin <- bin_maker(pred, th)
eq <- bin_maker(pred, th, inclusive = TRUE)
stopifnot(all(terra::values(bin)[2, ] == 0), all(terra::values(eq)[2, ] == 1),
          all(is.na(terra::values(bin)[11, ])), identical(names(bin), names(pred)))

# Recompute area from the occupied cells and distinguish zero range from a map
# with no usable data.
present <- which(terra::values(bin)[,1] == 1)
areas <- terra::values(terra::cellSize(small, unit = "km"))[present]
near(calc_ranges(bin, digits = 5, numeric.only = TRUE), rep(round(length(areas)*median(areas), 5), 2))
near(calc_ranges(bin, digits = 5, method = "sum", numeric.only = TRUE), rep(round(sum(areas), 5), 2))
stopifnot(is.list(calc_ranges(bin)))
zero <- small * 0
near(calc_ranges(zero, numeric.only = TRUE), 0)
stopifnot(is.na(calc_ranges(zero + NA_real_, numeric.only = TRUE)))

# Check a known change in total suitability and the two extremes of Schoener
# dissimilarity, then exercise invalid map and threshold inputs.
near(calc_pred_diff(small, small / 2, "Dubos"), 50)
near(calc_pred_diff(small, small, "Schoener"), 0)
near(calc_pred_diff(bin[[1]], 1 - bin[[1]], "Schoener"), 100)
expect_error(calc_ranges(small), "0, 1 or NA")
expect_error(calc_pred_diff(zero, small, "Dubos"), "positive reference")
expect_error(calc_pred_diff(small, terra::aggregate(small, 2), "Schoener"), "same CRS")
expect_error(bin_maker(pred, c(0.5,NA)), "finite threshold")

# Build both plots so ggplot2 evaluates the layers with and without an overlay.
map <- plot_preds(mess, buffers[[1]], max_cells = 500)
stopifnot(inherits(map, "ggplot"))
invisible(ggplot2::ggplotGrob(map))
invisible(ggplot2::ggplotGrob(plot_preds(pred)))
cat("Spatial preparation, three sampling modes, projection diagnostics, binary maps and ranges passed.\n")
