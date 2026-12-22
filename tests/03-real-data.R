library(ENMwrap)

# Missing package data, lost cell order or a stale terra pointer break a fresh session.
e <- new.env(parent = baseenv())
expected <- c("example_occs", "example_envs", "example_bg", "example_folds")
utils::data(list = expected, package = "ENMwrap", envir = e)
stopifnot(all(expected %in% ls(e)))
o <- e$example_occs
b <- e$example_bg
g <- e$example_envs
f <- e$example_folds
stopifnot(identical(names(o), c("Bradypus variegatus", "Solanum acaule")),
          identical(names(b), c("A", "B")),
          identical(unname(vapply(o, nrow, integer(1))), c(97L, 128L)),
          all(vapply(b, nrow, integer(1)) == 1000L),
          inherits(g, "SpatRaster"), terra::is.lonlat(g), terra::hasValues(g),
          all(terra::res(g) == 0.5), nrow(g) == 118, ncol(g) == 122,
          identical(names(g), c("bio1", "bio7", "bio12", "bio17")),
          sum(complete.cases(terra::values(g))) == 6422L)
# The Java prediction method used by MaxEnt needs a double predictor matrix.
wide <- terra::rast(system.file("extdata", "americas.tif", package = "ENMwrap", mustWork = TRUE))
for (grid in list(g, wide)) {
  z <- terra::extract(grid, o[[1]], ID = FALSE)
  stopifnot(is.double(as.matrix(z)))
}
cells <- function(d) {
  stopifnot(identical(names(d), c("long", "lat")),
            all(complete.cases(terra::extract(g, d, ID = FALSE))))
  id <- terra::cellFromXY(g, as.matrix(d))
  stopifnot(!anyNA(id), !anyDuplicated(id))
  id
}
oc <- lapply(o, cells)
bc <- lapply(b, cells)
# Known cell IDs from the independent benchmark input manifest.
stopifnot(all(head(oc[[1]], 3) == c(2095, 2599, 2470)),
          all(head(oc[[2]], 2) == c(9940, 7979)),
          all(head(bc$A, 3) == c(13734, 2983, 6198)),
          !anyDuplicated(unlist(bc)), !length(intersect(unlist(oc), unlist(bc))))

# Check row alignment and verify the two paired designs cannot silently diverge.
for (scheme in list(f, f$benchmark)) {
  for (job in c("multisp", "multibg")) {
    part <- scheme[[job]]
    stopifnot(inherits(part, "enm_folds"), length(part$user.grp) == 2L)
    for (i in 1:2) {
      sites <- o[[if (job == "multisp") i else 1L]]
      bg <- b[[if (job == "multibg") i else 1L]]
      ids <- part$user.grp[[i]]
      stopifnot(identical(part$occs.folds[[i]][1:2], sites),
                identical(part$bg.folds[[i]][1:2], bg),
                identical(part$occs.folds[[i]]$fold_id, ids$occs.grp),
                identical(part$bg.folds[[i]]$fold_id, ids$bg.grp),
                setequal(ids$occs.grp, 1:3))
    }
  }
  stopifnot(identical(scheme$multisp$user.grp[[1]], scheme$multibg$user.grp[[1]]),
            identical(scheme$multisp$user.grp[[1]]$bg.grp, scheme$multisp$user.grp[[2]]$bg.grp),
            identical(scheme$multibg$user.grp[[1]]$occs.grp, scheme$multibg$user.grp[[2]]$occs.grp))
}
stopifnot(all(f$benchmark$multibg$user.grp[[2]]$bg.grp == 0),
          identical(as.integer(table(f$benchmark$multisp$user.grp[[1]]$occs.grp)), c(33L,32L,32L)),
          identical(as.integer(table(f$benchmark$multisp$user.grp[[2]]$occs.grp)), c(43L,43L,42L)))
# No five-degree training block can also be a validation block in the spatial design.
points <- rbind(f$multisp$occs.folds[[1]], f$multisp$occs.folds[[2]],
                f$multibg$bg.folds[[1]], f$multibg$bg.folds[[2]])
block <- interaction(floor((points$long + 95) / 5), floor((19 - points$lat) / 5), drop = TRUE)
stopifnot(all(vapply(split(points$fold_id, block), function(ids) length(unique(ids)) == 1L, logical(1))),
          all(vapply(f$multibg$user.grp, function(ids) setequal(ids$bg.grp, 1:3), logical(1))))
cat("Real-data geometry, occurrence cells, paired backgrounds and spatial fold alignment passed.\n")
