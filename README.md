# ENMwrap

Development version 0.1.0.9002 of [Yucheol Shin's ENMwrap](https://github.com/yucheols/ENMwrap). The package prepares occurrence and background data, tunes MaxEnt models with ENMeval, and projects, compares and plots the selected models. All 21 public function names are retained. Grid inputs and outputs are `terra::SpatRaster` objects.

## Try the bundled data

After installing ENMwrap, run the following in a fresh R session. The four inputs are included in this package. Loading them requires no download, Java, ENMeval or blockCV.

```r
library(ENMwrap)
data(example_occs, example_envs, example_bg, example_folds, package = "ENMwrap")
vapply(example_occs, nrow, integer(1))
names(example_envs)
vignette("real-data", package = "ENMwrap")
```

The [worked example](vignettes/real-data.Rmd) uses 97 brown-throated sloth locations and 128 wild potato locations. The four climate bands and both disjoint 1,000-point backgrounds match the real-data benchmark. Each call to `data(example_envs)` creates a fresh SpatRaster. A wider projection grid is available at `system.file("extdata", "americas.tif", package = "ENMwrap")`.

| Workflow | Occurrence input | Background input | Spatial folds for `user.grp` |
|---|---|---|---|
| `test_multisp()` | `example_occs` | `example_bg$A` | `example_folds$multisp` |
| `test_multibg()` | `example_occs[[1]]` | `example_bg` | `example_folds$multibg` |

Use `partitions = "user"` and keep the rows in order. Use `example_folds$benchmark$multisp` or `example_folds$benchmark$multibg` to replay the original random-fold benchmark. The main example uses five-degree spatial blocks, which can change validation scores. See [data credits](inst/extdata/SOURCES.md) and the [rebuild script](data-raw/prepare-examples.R).

## Installation

**Start here for a legacy-free installation.** Extract the complete project ZIP and open `ENMwrap.Rproj`. Use a fresh R session with your working directory set to the folder containing `DESCRIPTION`. Install R 4.2 or newer and a compatible Java runtime. External system libraries and compilers may be needed when CRAN binaries are unavailable.

```r
source("tools/install-strict.R")
install_enmwrap_strict()
library(ENMwrap)
vignette("real-data", package = "ENMwrap")
```

The installer downloads dependencies and builds the local packages in a sibling folder named `ENMwrap-library`. It sets library paths for the current R session and its children. It leaves the default R library and startup files unchanged. Use a new library for this build. If your base installation already includes legacy packages, start with a clean R installation. You can also specify `lib` and a local path to the original CRAN `ENMeval_2.0.6.tar.gz` using `archive`. The optional source edit requires that exact release.

In later sessions, open the project and run the following.

```r
source("tools/install-strict.R")
use_enmwrap_library()
library(ENMwrap)
```

### Why the local ENMeval build exists

[ENMeval 2.0.6](https://cran.r-project.org/package=ENMeval) directly uses terra, but its required rangeModelMetadata dependency reaches raster through spocc, ridigbio and leaflet. The local installer builds ENMeval 2.0.6.9001 from a checked copy of the CRAN source. It makes the template package optional and leaves model fitting, clamping, cross-validation and AICc unchanged. With no template package installed, automatic range-model metadata is empty. The strict library also omits ecospat, so continuous Boyce index values are unavailable. Neither ENMwrap selection rule uses them.

This local version requires maintenance across upstream releases. Review [the small source edit](tools/prepare-ENMeval.R) before adopting it. No local fork is needed if only ENMwrap's direct calls must be free of legacy packages. An ordinary CRAN ENMeval installation can still install raster indirectly. Avoid installing every suggested dependency if you need a strictly clean library.

### Using existing dependencies

With terra, predicts, sf, MASS, ggplot2 and rlang installed, the source tarball installs with `install.packages("ENMwrap_0.1.0.9002.tar.gz", repos = NULL, type = "source")` from its containing directory. Use ENMeval and rJava for MaxEnt tuning, automap for `block_size()` and blockCV for `fold_maker()`. Check `DESCRIPTION` for minimum versions. The ZIP contains the local installer, editable package sources, tests, data preparation and benchmark. Both distributions include the ready-to-use example and rendered vignette. Rebuilding the vignette from source also requires knitr, rmarkdown and Pandoc.

## A complete workflow

[The runnable example](inst/examples/pipeline.R) generates synthetic predictors, trains two species, compares two backgrounds for a single species, projects a warmer scenario, calculates ranges and produces response and map plots. It runs without external ecological data. For your own data, start with a `records` table containing species, long and lat and an `envs` SpatRaster. Coordinates must already be in the grid CRS, including projected x and y if applicable. Keep taxon and background lists in the same order as the model inputs.

```r
library(ENMwrap)
set.seed(42)
taxa <- unique(as.character(records$species))
raw <- make_occs_list(records, taxa, "long", "lat")
clean <- na_cleaner(raw, envs, "long", "lat", drop = FALSE)
sites <- occs_thinner(clean, envs, "long", "lat")
bg <- bg_sampler(envs, n = 10000, occs_list = sites)
widths <- block_size(bg, envs, num_sample = 2000)
# Review widths and fold balance for your study area before fitting.
folds <- fold_maker(sites, bg, envs, k = 4, block.size = widths)
lapply(folds$user.grp, function(g) table(g$occs.grp))

fit <- test_multisp(taxa, sites, envs, bg,
                   tune.args = list(fc = c("L", "LQ", "LQH"), rm = c(1, 2)),
                   partitions = "user", user.grp = folds,
                   type = "type2", strategy = "selected")
cuts <- get_thresh(fit$preds, sites, type = "p10")
binary <- bin_maker(fit$preds, cuts)
calc_ranges(binary, method = "sum", numeric.only = TRUE)
plot_preds(fit$preds)
```

Pass the whole fold object to enable row-order validation. The first two entries still contain occurrence and background tables. A single shared background table is accepted by `test_multisp()`. For `test_multibg()`, pass a named list of backgrounds. Pass the same occurrence partition vector across competing backgrounds when your design calls for a paired comparison.

## Choosing a tuning strategy

| Strategy | When to use it | Cost per job for G parameter settings |
|---|---|---|
| `full` | Conservative default. Use for categorical predictors. | G output maps plus G raw maps for AICc |
| `selected` | Continuous predictors and either selection rule | One output map plus G raw maps for grid-based AICc |
| `points` | Continuous predictors and type1 only, excluding checkerboard | One output map. AICc uses the background and its columns have a .bg suffix |

Type1 ranks by minimum 10 percent omission, minimum AUC difference and maximum validation AUC. Type2 first requires delta AICc at most two, then ranks by omission and validation AUC. An exact tie issues a warning and uses the first eligible row. `numCores` defaults to one. Benchmark the full batch before increasing it. For large scenarios, `model_predictr(..., files = paths)` writes each result to a new file.

See [migration notes](MIGRATION.md) for sampling assumptions, thresholds and the helper changes. Please cite the modelling and spatial analysis packages used in your workflow.
