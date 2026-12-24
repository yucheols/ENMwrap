# Run from the ENMwrap source directory in a fresh R session to rebuild the data.
# Reference inputs: ENMeval 2.0.6, predicts 0.2-2, terra 1.9-67, R 4.6.0.
# See inst/extdata/SOURCES.md for provenance, transformations and credits.
stopifnot(file.exists("DESCRIPTION"), read.dcf("DESCRIPTION")[1, "Package"] == "ENMwrap")
dir.create("data", showWarnings = FALSE)
dir.create("inst/extdata", showWarnings = FALSE, recursive = TRUE)

# Check the source record counts and potato species label before filtering.
utils::data("bvariegatus", package = "ENMeval")
acaule <- utils::read.csv(system.file("ex/acaule.csv", package = "predicts", mustWork = TRUE))
stopifnot(nrow(bvariegatus) == 476L, nrow(acaule) == 1366L,
          all(grepl("^Solanum acaule", acaule$species, ignore.case = TRUE)))

# Keep all four predictors at their original extent for projection.
variables <- c("bio1", "bio7", "bio12", "bio17")
world <- terra::rast(system.file("ex/bio.tif", package = "predicts", mustWork = TRUE))[[variables]]
path <- "inst/extdata/americas.tif"
# Float storage keeps the original values exact and makes terra::extract()
# return numeric columns for the Java MaxEnt double-matrix interface.
terra::writeRaster(world, path, datatype = "FLT4S", overwrite = TRUE,
                   gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3"))

# Reopen the file and check geometry, band order and values before using it to
# assign cell numbers.
saved <- terra::rast(path)
stopifnot(terra::compareGeom(world, saved), identical(names(saved), variables),
          isTRUE(all.equal(terra::values(saved), terra::values(world), tolerance = 0)))

# Use the same calibration crop as data/example_envs.R. Retain the first record
# per species in each cell with all four predictors.
grid <- terra::crop(saved, terra::ext(-95, -34, -40, 19))
valid <- which(rowSums(!is.finite(terra::values(grid))) == 0L)
clean <- function(x) {
  names(x) <- c("long", "lat")
  x <- x[is.finite(x$long) & is.finite(x$lat), , drop = FALSE]
  cells <- terra::cellFromXY(grid, as.matrix(x))
  x <- x[cells %in% valid & !duplicated(cells), , drop = FALSE]
  rownames(x) <- NULL
  x
}
example_occs <- list(
  "Bradypus variegatus" = clean(bvariegatus[, c("longitude", "latitude")]),
  "Solanum acaule" = clean(acaule[, c("lon", "lat")])
)
stopifnot(length(valid) == 6422L, nrow(example_occs[[1]]) == 97L, nrow(example_occs[[2]]) == 128L)

# Exclude both species' occupied cells. One draw without replacement gives two
# disjoint background samples when split in half.
presences <- unlist(lapply(example_occs, function(x) terra::cellFromXY(grid, as.matrix(x))),
                    use.names = FALSE)
set.seed(43021, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
draw <- sample(setdiff(valid, presences), 2000L, replace = FALSE)
centres <- function(ids) {
  d <- as.data.frame(terra::xyFromCell(grid, ids))
  names(d) <- c("long", "lat")
  d
}
example_bg <- list(A = centres(draw[1:1000]), B = centres(draw[1001:2000]))
# Fixed random occurrence folds from the benchmark. Background group 0 is shared.
random_ids <- lapply(example_occs, function(x) sample(rep_len(1:3, nrow(x))))
shared <- lapply(example_bg, function(x) integer(nrow(x)))
# One spatial assignment over both taxa and backgrounds. Adjacent blocks sharing
# a side get different folds. Blocks are clipped at the south and east edges.
spatial_ids <- function(x) {
  east <- floor((x$long + 95) / 5)
  south <- floor((19 - x$lat) / 5)
  as.integer(1 + (east + south) %% 3)
}
make_design <- function(occ_ids, bg_ids) {
  # Keep the coordinates and fold IDs together, as fold_maker() does. Derive
  # ENMeval's group vectors from these same rows.
  pair <- function(i, j, labels) {
    group <- function(x) stats::setNames(x, labels)
    occ <- group(lapply(i, function(k) data.frame(example_occs[[k]], occ = 1L, fold_id = occ_ids[[k]])))
    bg <- group(lapply(j, function(k) data.frame(example_bg[[k]], occ = 0L, fold_id = bg_ids[[k]])))
    ids <- group(Map(function(a, b) list(occs.grp = a$fold_id, bg.grp = b$fold_id), occ, bg))
    structure(list(occs.folds = occ, bg.folds = bg, user.grp = ids), class = c("enm_folds", "list"))
  }

  # For test_multisp() reuse background A for both species. For test_multibg()
  # reuse the sloth occurrences for both backgrounds.
  list(multisp = pair(1:2, c(1L, 1L), names(example_occs)),
       multibg = pair(c(1L, 1L), 1:2, names(example_bg)))
}

# Use spatial folds by default and retain the random folds for reproducing the
# benchmark.
example_folds <- make_design(lapply(example_occs, spatial_ids), lapply(example_bg, spatial_ids))
example_folds$benchmark <- make_design(random_ids, shared)
print(lapply(example_folds$multisp$user.grp, function(g) table(g$occs.grp)))

# Save only ordinary R objects here. The climate grid is loaded from disk.
save(example_occs, file = "data/example_occs.rda", compress = "xz", version = 3)
save(example_bg, file = "data/example_bg.rda", compress = "xz", version = 3)
save(example_folds, file = "data/example_folds.rda", compress = "xz", version = 3)
