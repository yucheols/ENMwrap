# Migration notes

Based on [ENMwrap bc1eeb8](https://github.com/yucheols/ENMwrap/tree/bc1eeb8d794176c779136ea0a7e7e0acbc2a5f95). The original function names and required argument order remain available. The local development version is 0.1.0.9002. The package code uses GPL-3 to match the original repository's license file. Review the changes below before comparing with historical runs.

Version 0.1.0.9002 adds the real-data examples and a vignette. The tuning and prediction functions are unchanged from 0.1.0.9001. Use the `benchmark` entry in `example_folds` for the previous random partitions. See [dataset sources and attribution](inst/extdata/SOURCES.md).

## Spatial inputs

- Open environmental files with `terra::rast(file_paths)` and give each predictor a unique name. Pass an existing populated SpatRaster directly. Calling `terra::rast(existing_grid)` creates a geometry template that can have no values.
- Keep x and y in that order and in the environmental CRS. Column names such as long and lat do not perform a coordinate transformation. Spatial operations requiring a CRS will reject missing CRS metadata. Scenario maps returned together must share a grid. Predictor names must agree even when layer order differs.
- Use sf or SpatVector for polygons. Polygon inputs with a known different CRS are transformed to the target grid. The ggplot helper also accepts legacy long, lat and group data frames. It assumes these are already in the grid CRS.

## Changes by workflow stage

| Functions | Behavior and compatibility |
|---|---|
| `make_occs_list` and `na_cleaner` | Split once in requested species order. Clean invalid coordinates and rows with missing data across any predictor. The one-table case retains the old data frame return by default. Use `drop = FALSE` to keep a list. |
| `occs_thinner` | Select one complete point per cell. Random selection remains the default. The old package's exact random sequence is not reproduced. Use `keep = "first"` for deterministic retention. Its species column is accepted directly by the other functions. |
| `buff_maker` and `get_bias_grid` | Buffers use metre widths on geographic data and return dissolved sf polygons in the input CRS. This replaces the single global Eckert IV projection. Density is calculated at the original cell centers from distinct occupied cells, so no extra resampling is required. Unusable bandwidths and empty masks give explicit errors. |
| `bg_sampler` | Sample without replacement from cells with complete predictors. Buffered samples require cell centers inside the polygons. Geographic random sampling accounts for latitude. Bias sampling uses positive finite weights directly. With points supplied, `excludep` applies to every method, including bias. Without points, bias sampling returns one shared data frame. Sparse and weighted sampling retain candidate cells in row blocks. |
| `block_size` | The former all-zero response carried no variation. Fit variograms to continuous predictor values at sampled distinct input cells using automap, the fitting library used by blockCV. Report the median fitted range in metres. A range is a starting point for fold design. Inspect the resulting folds. |
| `fold_maker` | Use the grid CRS and blockCV spatial blocks. Reject missing cells and duplicate occurrence cells before assigning folds. The first two list elements keep the point tables. The new `user.grp` element contains ENMeval vectors. Passing the whole object also checks the input coordinates and their row order. |
| `test_multibg` and `test_multisp` | One shared worker processes one job at a time. Metrics and layers are assembled once at the end. Model, importance and map lookup share one character tuning key. `occs.testing` supports withheld evaluation. The original inclusive delta AICc cutoff and the MaxEnt Java backend are retained. |
| `model_predictr` | Reuse the populated grid for every model. Give one output name per model or scenario. Optional file paths must be unused. No implicit projection or resampling is applied. |
| `unit_check` and `box_data` | Extract all predictors together. Unit checks compare matching predictor names over the same complete sampled locations. These are sampled maxima and do not establish unit equivalence. |
| `do_mess` | Use predicts with one reference extraction. Match predictor order before calculating each scenario and mask cells with any missing predictor. Continuous layers with constant reference values are rejected. |
| `get_thresh` and `bin_maker` | Calculate cutoffs from finite occurrence predictions without rewriting a full map. For p10 the descending rank is the floor of 0.9n below ten sites and the ceiling otherwise, bounded below by one. The default presence rule is strictly greater than the threshold. Use `inclusive = TRUE` to keep equal values, for example for a zero-omission MTP map. Named thresholds must match layer names. For a deliberate positional transfer to renamed scenarios, verify ordering before using `unname(cutoffs)`. |
| `calc_ranges` | The default retains occupied-cell count times median area using terra's area calculation. `method = "sum"` sums cell areas and is preferable for variable-area cells and large file-backed grids. An empty presence map returns zero. An entirely missing map returns NA. |
| `calc_pred_diff` | Dubos uses absolute total change divided by the baseline total. Schoener normalizes the two layers on the same valid region and returns 100 times one minus D. This removes the other overlap and correlation calculations. Different missing-data footprints can change comparisons with previous analyses. |
| `plot_preds` | Plot at most approximately 100,000 cells per panel by default. `max_cells = Inf` uses the full grid. Display sampling leaves the analysis grid unchanged. |
| `resp_data_pull` and `plot_response` | Request all variables in one partial-response call with plotting disabled. Bind results once and give different species separate panels. |
| Package startup | Quiet startup is available via `suppressPackageStartupMessages(library(ENMwrap))`. Dependencies are declared and functions use qualified calls. |

## Reproduce the checks

Use the clean session described in [README.md](README.md). The following runs both suites against the installed package. Strict mode requires the complete modelling dependencies, including Java, and fails if the previous spatial toolchain is visible.

```r
source("tools/install-strict.R")
use_enmwrap_library()
Sys.setenv(ENMWRAP_STRICT = "true")
source("tests/01-spatial.R", chdir = TRUE)
source("tests/02-pipeline.R", chdir = TRUE)
source("tools/bench-extraction.R")
benchmark_extraction()
```

The extraction comparison uses a synthetic 200 by 250 grid, 12 continuous layers and 5,000 identical sample locations. It checks value and ordering agreement before alternating the evaluation order. Median elapsed times in the development run were 0.31 seconds for separate layer extractions and 0.03 seconds for `box_data()` across five repetitions. This isolates extraction overhead. It does not predict a tenfold reduction in model tuning time.

The tests use synthetic continuous predictors. Before changing production defaults, run a representative species and background with fixed folds, then compare selected settings, AICc where applicable, prediction values, masks and geometry. Revisit sampling rules, block widths and threshold equality if exact agreement with a historical analysis matters. Very large jobs, categorical prediction layers, other platforms and real study datasets require separate validation.
