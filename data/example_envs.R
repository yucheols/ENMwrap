# Construct a fresh terra object in the calling R session. A serialized
# SpatRaster would contain a process-specific external pointer.
example_envs <- local({
  # During load_all() the data script runs before inst/ has been installed.
  root <- getNamespaceInfo(asNamespace("ENMwrap"), "path")
  path <- file.path(root, "inst", "extdata", "americas.tif")
  if (!file.exists(path)) {
    path <- system.file("extdata", "americas.tif", package = "ENMwrap", mustWork = TRUE)
  }

  # Match the crop used to build the occurrence and background tables. The full
  # GeoTIFF stays available for projection.
  terra::crop(terra::rast(path), terra::ext(-95, -34, -40, 19))
})
