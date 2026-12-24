# The NULL below anchors a shared help topic for four datasets. The tables are
# built in data-raw/prepare-examples.R. When data() loads example_envs,
# data/example_envs.R opens the packaged climate file in the current session.

#' Real occurrence records, climate surfaces and validation folds
#'
#' Use [utils::data()] to load these four objects in a new session. Loading
#' them requires no download, Java runtime or model fit. Each load of
#' \code{example_envs} opens the packaged GeoTIFF and creates a new
#' \code{terra} object. The occurrence and background tables are in WGS84
#' longitude and latitude, with one point per occupied or sampled cell.
#'
#' @name example_occs
#' @aliases example_envs example_bg example_folds
#' @docType data
#' @usage
#' example_occs
#' example_envs
#' example_bg
#' example_folds
#' @format
#' \describe{
#'   \item{\code{example_occs}}{A named list of two data frames with numeric
#'     columns \code{long} and \code{lat}. The first contains 97 records for
#'     \emph{Bradypus variegatus} and the second contains 128 records for
#'     \emph{Solanum acaule}, including infraspecific names.}
#'   \item{\code{example_envs}}{A 118 by 122 cell \code{SpatRaster} at
#'     half-degree resolution, spanning 95 to 34 degrees west and 40 degrees
#'     south to 19 degrees north. Its 6,422 complete cells contain annual mean
#'     temperature (\code{bio1}), annual temperature range (\code{bio7}),
#'     annual precipitation (\code{bio12}) and precipitation of the driest
#'     quarter (\code{bio17}). Original layer units are retained.}
#'   \item{\code{example_bg}}{A named list of two data frames, A and B.
#'     Each contains 1,000 cell centres in columns \code{long} and \code{lat}.
#'     Both samples exclude occupied cells of both species. A and B are disjoint.}
#'   \item{\code{example_folds}}{A list with entries \code{multisp},
#'     \code{multibg} and \code{benchmark}. The first two are \code{enm_folds}
#'     objects in [fold_maker()] format. The last contains the same two
#'     designs using the original benchmark's random occurrence partitions.}
#' }
#' @details
#' Pass \code{example_folds$multisp} as \code{user.grp} to [test_multisp()]
#' with both occurrence tables and the shared background \code{example_bg$A}.
#' Pass \code{example_folds$multibg} to [test_multibg()] with the first
#' species and both backgrounds. Use \code{partitions = "user"} in each
#' case. Preserve the supplied row order and regenerate folds after filtering.
#'
#' Spatial folds use five-degree blocks counted east and south from the
#' northwestern corner. The fold is one plus the sum of the zero-based block
#' indices modulo three. All points in a block share a fold. The benchmark
#' uses seed 43021 for sampling and balanced random occurrence folds, with
#' background group zero shared across folds. These designs illustrate the API
#' and do not establish a suitable validation distance for either species.
#'
#' The full projection grid is available via
#' \code{system.file("extdata", "americas.tif", package = "ENMwrap")}.
#' See \code{vignette("real-data", package = "ENMwrap")} for the full workflow.
#' @source
#' GBIF records from \href{https://jamiemkass.github.io/ENMeval/reference/bvariegatus.html}{ENMeval}
#' and the \href{https://rspatial.org/sdm/2_sdm_occdata.html}{predicts wild potato example}.
#' Climate layers from \href{https://rspatial.org/sdm/4_sdm_envdata.html}{predicts},
#' originally WorldClim (Hijmans et al., 2005).
#' See \code{system.file("extdata", "SOURCES.md", package = "ENMwrap")} for credits.
#' @examples
#' data(example_occs, example_envs, example_bg, example_folds, package = "ENMwrap")
#' vapply(example_occs, nrow, integer(1))
#' names(example_envs)
#' lapply(example_folds$multisp$user.grp, function(x) table(x$occs.grp))
#' head(terra::extract(example_envs, example_occs[[1]], ID = FALSE))
#' @keywords datasets
NULL
