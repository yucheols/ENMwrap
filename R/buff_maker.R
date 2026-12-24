#' Build a dissolved buffer for each set of occurrence points
#'
#' @param occs_list One or more coordinate tables in the environmental grid CRS.
#' @param envs SpatRaster with a defined CRS.
#' @param buff_dist Positive radius in metres.
#' @return List of sf polygons in the original grid CRS for [bg_sampler()].
#' @export
buff_maker <- function(occs_list, envs, buff_dist) {
  .ew_env(envs, "envs")
  .ew_positive(buff_dist, "buff_dist")
  crs <- .ew_crs(envs)

  # Buffer each distinct location once per set. Input coordinates already use
  # the environmental grid's CRS.
  .ew_each(.ew_list(occs_list, "occs_list"), "buffer", function(d, i) {
    xy <- unique(.ew_coords(d))
    pts <- terra::vect(as.matrix(xy), type = "points", crs = crs$wkt)
    # On a geodetic CRS terra interprets width in metres, even for inputs
    # originally projected in other units. Dissolve before transforming back.
    geo <- terra::project(pts, "EPSG:4326")
    buffers <- terra::buffer(geo, width = buff_dist, quadsegs = 30L)
    out <- terra::aggregate(buffers, dissolve = TRUE)

    # Return the merged region in the grid CRS for bg_sampler().
    sf::st_transform(sf::st_as_sf(out), crs)
  })
}
