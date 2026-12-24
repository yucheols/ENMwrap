#' Tune MaxEnt for multiple species
#'
#' @param taxon.list Character vector of unique taxon names in job order.
#' @param occs.list One coordinate table per species, including the output of [occs_thinner()].
#' @param bg One shared background data frame or a list with one table per species.
#'   Coordinate names, order and CRS must agree with the occurrences.
#' @param envs Populated SpatRaster with two or more uniquely named predictors.
#' @param tune.args Named list with distinct feature classes `fc` in LQHPT order
#'   and positive regularization multipliers `rm`.
#' @param partitions One of randomkfold, block, checkerboard, jackknife, user or testing.
#' @param partition.settings Optional list for ENMeval, for example `list(kfolds = 5)`.
#' @param user.grp For user folds, the output of [fold_maker()] or a list of
#'   pairs of `occs.grp` and `bg.grp` vectors in the exact input row order.
#' @param type For type1 minimize 10 percent omission, minimize AUC difference
#'   and maximize validation AUC. For type2 require delta AICc at most two,
#'   minimize 10 percent omission and maximize validation AUC. Exact ties use
#'   the first ENMeval result row with a warning.
#' @param strategy Choose full for standard ENMeval, selected to defer the
#'   output map until selection, or points for table-based type1 evaluation.
#'   The last two require continuous predictors. Points uses background-based
#'   AICc, identifies those columns with a .bg suffix and excludes checkerboard.
#' @param numCores Positive integer worker cap for each ENMeval fit.
#' @param occs.testing Held-out records for testing, with one data frame for
#'   the focal species or one per species in list order.
#' @param quiet Logical. Suppress wrapper progress and request quiet evaluation.
#' @return A list with metrics, named models, a multilayer SpatRaster named
#'   preds and named variable contributions in contrib. Species runs also
#'   return taxon.list. Jobs are matched by input position.
#' @export
test_multisp <- function(taxon.list, occs.list, envs, bg, tune.args, partitions,
                         partition.settings = NULL, user.grp = NULL, type,
                         strategy = "full", numCores = 1L, occs.testing = NULL, quiet = FALSE) {
  # Pair each taxon with its occurrence table by position. In tuning.R,
  # .ew_batch() shares a single background table or pairs a list by position,
  # then calls .ew_fit() once per species.
  .ew_batch(taxon.list, occs.list, envs, bg, tune.args, partitions, partition.settings,
            user.grp, type, strategy, numCores, occs.testing, quiet, by_species = TRUE)
}
