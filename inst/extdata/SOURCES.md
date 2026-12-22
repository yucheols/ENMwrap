# ENMwrap example data

## Occurrences
These tables derive from GBIF records already distributed with two R packages.
Only the longitude and latitude columns are retained. Credit the original
providers, GBIF and the source packages if you use the examples.

- Brown-throated sloth, *Bradypus variegatus*. Source [ENMeval 2.0.6, bvariegatus](https://jamiemkass.github.io/ENMeval/reference/bvariegatus.html), distributed under GPL-3. The original table has 476 rows. All have usable coordinates and complete predictors in the calibration region. We retained 97 occupied cells.
- Wild potato, *Solanum acaule*. Source [predicts 0.2-2, ex/acaule.csv](https://rspatial.org/sdm/2_sdm_occdata.html), distributed with the GPL-3-or-later package. The January 2013 GBIF sample includes infraspecific records. Of 1,366 rows, 1,082 have finite coordinates and 1,065 intersect complete climate cells in the region. We retained 128 occupied cells.

We kept the first record in source order per occupied half-degree cell within
95 degrees W to 34 degrees W and 40 degrees S to 19 degrees N, after removing
incomplete locations. Points remain at recorded coordinates. No additional
taxonomic or geographic review was performed. These are educational data.

## Climate
The four historical layers in americas.tif are a lossless subset of
[the climate example](https://rspatial.org/sdm/4_sdm_envdata.html) in
predicts 0.2-2, ex/bio.tif. Source credit goes to R. J. Hijmans,
S. E. Cameron, J. L. Parra, P. G. Jones and A. Jarvis (2005),
[Very high resolution interpolated climate surfaces for global land areas](https://doi.org/10.1002/joc.1276),
International Journal of Climatology 25, 1965–1978.
[Historical WorldClim 1.4 data](https://www.worldclim.org/data/v1.4/worldclim14.html)
are available under [CC BY-SA 4.0](https://creativecommons.org/licenses/by-sa/4.0/).
The climate subset is shared under the same terms. The package code is GPL-3.

Changes include keeping only bands bio1, bio7, bio12 and bio17, and encoding
the original values as compressed 32-bit floating-point numbers. No interpolation,
unit conversion or resampling was performed. The file covers 125 degrees W
to 32 degrees W and 56 degrees S to 40 degrees N in WGS84. Loading example_envs
crops to the smaller calibration extent. Ocean and missing cells remain missing.

## Sampling and validation
Using seed 43021, we drew 2,000 distinct cell centres from the complete
calibration cells, excluding both species' occurrence cells. The first 1,000
are A and the second 1,000 are B. The spatial scheme assigns five-degree
blocks to three folds, counting east and south from the northwestern corner.
The random scheme uses balanced random occurrence folds with a shared
background. See the editable source project's data-raw/prepare-examples.R.
