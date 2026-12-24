# Optional experiment for users who cannot install raster, including indirectly.
# This operates on a fresh unpacked copy of CRAN ENMeval 2.0.6 (GPL-3).
# It does not install packages, change an existing library or access the network.
# Use a separate project library. See the README for installation and limitations.
prepare_ENMeval <- function(archive, dest) {
  # The replacements below depend on the exact upstream source. Check the
  # archive before extracting it into a fresh directory.
  if (!file.exists(archive) ||
      !identical(unname(tools::md5sum(archive)), "87d4126ca18eb6f8b7c8d26bf0814231")) {
    stop("Expected the unmodified ENMeval_2.0.6.tar.gz from CRAN. Check the file and version.",
         call. = FALSE)
  }
  if (file.exists(dest) || !dir.create(dest, recursive = TRUE)) {
    stop("Use a new, writable directory for dest.", call. = FALSE)
  }
  utils::untar(archive, exdir = dest)
  root <- file.path(dest, "ENMeval")

  # Require a single matching line for each edit so unexpected source changes
  # stop the preparation.
  edit <- function(file, before, after) {
    path <- file.path(root, file)
    lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
    pos <- which(trimws(lines) == before)
    if (length(pos) != 1L) stop("Unexpected source in ", file, call. = FALSE)
    lines[pos] <- after
    writeLines(lines, path, sep = "\n", useBytes = TRUE)
  }

  # Give the local build its own version and move rangeModelMetadata from
  # Imports to Suggests.
  edit("DESCRIPTION", "Version: 2.0.6", "Version: 2.0.6.9001")
  edit("DESCRIPTION", "glmnet, rangeModelMetadata, rlang", "        glmnet, rlang")
  edit("DESCRIPTION", "geodata, usdm", "        geodata, usdm, rangeModelMetadata")

  # Use the original template when available. Otherwise report the omission and
  # return an empty metadata list.
  edit("R/rmm.R", "rmm <- rangeModelMetadata::rmmTemplate()",
       paste(c('    if (!requireNamespace("rangeModelMetadata", quietly = TRUE)) {',
               '      message("Skipping the metadata template because rangeModelMetadata is unavailable.")',
               '      return(list())', '    }',
               '    rmm <- rangeModelMetadata::rmmTemplate()'), collapse = "\n"))
  # The distribution checksum file is stale for the edited sources.
  if (file.exists(file.path(root, "MD5"))) {
    if (!file.rename(file.path(root, "MD5"), file.path(dest, "original-MD5"))) {
      stop("Could not move the original source manifest outside the edited tree.")
    }
  }
  normalizePath(root)
}
