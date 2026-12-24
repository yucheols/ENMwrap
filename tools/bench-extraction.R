# Run from the package root with an installed ENMwrap. This measures
# extraction strategies on the same terra grid, not a comparison of packages.
benchmark_extraction <- function(repeats = 5L) {
  # Generate one grid and one set of sites outside the timed runs.
  set.seed(818)
  d <- terra::rast(nrows = 200, ncols = 250, nlyrs = 12, xmin = 0, xmax = 10,
                   ymin = 0, ymax = 8, crs = "EPSG:4326")
  terra::values(d) <- matrix(runif(terra::ncell(d) * terra::nlyr(d)), ncol = terra::nlyr(d))
  names(d) <- paste0("bio", seq_len(terra::nlyr(d)))
  xy <- as.data.frame(terra::xyFromCell(d, sample.int(terra::ncell(d), 5000)))

  # Build the same long table by reading layers individually and by extracting
  # all layers together with box_data().
  by_layer <- function() {
    do.call(rbind, lapply(seq_len(terra::nlyr(d)), function(i) {
      z <- terra::extract(d[[i]], xy, ID = FALSE)
      data.frame(val = z[[1L]], var = names(d)[i], Species = "Example")
    }))
  }
  together <- function() ENMwrap::box_data("Example", d, xy)

  # Check that the values and labels agree before comparing speed.
  stopifnot(isTRUE(all.equal(by_layer(), together(), check.attributes = FALSE)))
  results <- matrix(NA_real_, nrow = repeats, ncol = 2, dimnames = list(NULL, c("by_layer", "box_data")))
  fns <- list(by_layer, together)

  # Alternate which method runs first and collect garbage outside the timed
  # calls. Report elapsed seconds for each run and the medians.
  for (i in seq_len(repeats)) {
    order <- if (i %% 2L) 1:2 else 2:1
    for (j in order) {
      gc()
      results[i,j] <- system.time(fns[[j]](), gcFirst = FALSE)[["elapsed"]]
    }
  }
  print(results)
  print(apply(results, 2, median))
  invisible(results)
}
if (sys.nframe() == 0L) benchmark_extraction()
