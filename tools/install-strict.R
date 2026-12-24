# Source this script from the ENMwrap repository root in a fresh session.
# Nothing is installed until install_enmwrap_strict() is explicitly called.
use_enmwrap_library <- function(lib = "../ENMwrap-library") {
  # Set the library paths for this session and child R processes spawned during
  # installation.
  lib <- normalizePath(lib, winslash = "/", mustWork = TRUE)
  Sys.setenv(R_LIBS = lib, R_LIBS_USER = "NULL", R_LIBS_SITE = "NULL")
  .libPaths(lib, include.site = FALSE)

  # Look for excluded packages on disk and in memory. Changing library paths
  # alone cannot unload an existing namespace.
  blocked <- c("raster", "rgdal", "dismo", "rasterVis", "SDMtune", "ecospat", "ENMTools")
  visible <- unique(c(basename(find.package(blocked, quiet = TRUE)), intersect(loadedNamespaces(), blocked)))
  if (length(visible)) stop("Use a clean R session and base library. Found ", paste(visible, collapse = ", "))
  invisible(lib)
}

install_enmwrap_strict <- function(lib = "../ENMwrap-library", archive = NULL,
                                   repos = "https://cloud.r-project.org") {
  if (!file.exists("tools/prepare-ENMeval.R") || !file.exists("DESCRIPTION") ||
      read.dcf("DESCRIPTION")[1L, "Package"] != "ENMwrap") stop("Run from the ENMwrap package root.")
  if (!dir.exists(lib) && !dir.create(lib, recursive = TRUE)) stop("Cannot create the local library.")
  lib <- use_enmwrap_library(lib)
  source("tools/prepare-ENMeval.R", local = TRUE)

  # Accept a local archive or look for the pinned ENMeval version in both the
  # current and archived CRAN sources.
  if (is.null(archive)) {
    archive <- tempfile(fileext = ".tar.gz")
    base <- "https://cran.r-project.org/src/contrib/"
    file <- "ENMeval_2.0.6.tar.gz"
    ok <- FALSE
    for (path in c(file, paste0("Archive/ENMeval/", file))) {
      ok <- tryCatch(utils::download.file(paste0(base, path), archive, mode = "wb") == 0L,
                     error = function(e) FALSE)
      if (ok) break
    }
    if (!ok) stop("Could not obtain ENMeval 2.0.6. Pass the local source tarball as archive.")
  }

  # Prepare a separate ENMeval source tree with optional metadata support.
  src <- prepare_ENMeval(archive, tempfile("optional-metadata-"))
  deps <- c("terra", "maxnet", "predicts", "patchwork", "foreach", "dplyr", "tidyr",
            "ggplot2", "glmnet", "rlang", "rJava", "sf", "automap", "blockCV", "MASS")
  # A project-local library can be reused if its packages are already current.
  present <- rownames(utils::installed.packages())
  need <- setdiff(deps, present)
  if (length(need)) {
    db <- utils::available.packages(repos = repos)
    if (any(!need %in% rownames(db))) stop("Unavailable for this R version: ",
                                          paste(setdiff(need, rownames(db)), collapse = ", "))

    # Check indirect requirements too, before installing any missing packages.
    closure <- tools::package_dependencies(need, db, recursive = TRUE)
    if (any(c("raster","rgdal") %in% unlist(closure))) stop("A CRAN dependency now requires a legacy package.")
    utils::install.packages(need, lib = lib, repos = repos, dependencies = NA)
  }
  if (length(setdiff(deps, rownames(utils::installed.packages(noCache = TRUE)))))
    stop("At least one dependency did not install. Check the installation log.")

  # Install the prepared ENMeval first so ENMwrap resolves it locally.
  utils::install.packages(src, repos = NULL, type = "source", lib = lib)
  utils::install.packages(normalizePath(".", winslash = "/"), repos = NULL, type = "source", lib = lib)

  # Recheck which packages are visible and verify the installed versions
  # against the two local builds.
  use_enmwrap_library(lib)
  db <- utils::installed.packages(noCache = TRUE)
  if (!all(c("ENMwrap", "ENMeval") %in% rownames(db)) ||
      db["ENMeval","Version"] != "2.0.6.9001" ||
      db["ENMwrap","Version"] != read.dcf("DESCRIPTION")[1L,"Version"])
    stop("The requested local package builds were not installed. Inspect the install log.")

  # Inspect the installed dependency tree for legacy spatial packages.
  deps <- tools::package_dependencies(c("ENMwrap","ENMeval","blockCV","rJava","automap"), db, recursive = TRUE)
  stopifnot(!any(unlist(deps) %in% c("raster", "rgdal")))
  message("Local installation complete in ", lib, ". Use a compatible JVM for MaxEnt.")
  invisible(lib)
}
