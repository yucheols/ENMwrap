# This roxygen2 block documents the package and imports rlang's .data
# pronoun for column references in the plotting functions.

#' Tools for ecological niche modelling with terra
#'
#' Prepare occurrence and background tables, construct folds, fit MaxEnt
#' models and work with the resulting SpatRaster predictions. Supply x and y
#' coordinates in the reference system of the environmental layers.
#' @importFrom rlang .data
#' @keywords internal
"_PACKAGE"

.onAttach <- function(libname, pkgname) {
  # Show the citation reminder when library() attaches ENMwrap.
  packageStartupMessage("ENMwrap uses terra grids. Please cite the modelling packages you use.")
}
