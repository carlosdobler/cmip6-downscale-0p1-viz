# CMIP6 Downscale Dashboard

An R Shiny dashboard for evaluating Woodwell Risk's downscaled CMIP6 climate
data. It compares the downscaled output against ERA5-Land reanalysis (the
reference used for bias correction) and against the original driving GCM, to
assess both the quality of the downscaling and the direction/magnitude of the
bias correction.

Users select a climate variable, a CMIP6 model, a central year, and a
location, then load a 21-year daily window over a 12° x 12° footprint. The 
dashboard renders difference maps, as well as mean annual cycles, and 
distributional comparisons (eCDFs/CCDFs) for the three data sources at a 
chosen grid cell within that footprint.

For a full walkthrough of what each section of the app does, see
[text/how_to_use.md](text/how_to_use.md).

## Infrastructure

- **R / Shiny** (with `bslib`) for the app and UI.
- **reticulate**, bridging to Python's **xarray**, **zarr**, **dask**, and
  **gcsfs** to lazily read Zarr stores from Google Cloud Storage.
- **stars** and **sf** for spatial data handling.
- **ggplot2**, **colorspace**, **patchwork**, and **ggtext** for the maps and
  statistical plots.
- **arrow** for reading vector (parquet) data, and **dplyr**/**tidyr**/
  **lubridate**/**slider** for data wrangling.

Data sources:

- Reanalysis: ERA5-Land daily aggregates (Zarr, GCS).
- Downscaled: CMIP6 models downscaled by Woodwell Risk (Zarr, GCS).
- GCM: original CMIP6 model output (Zarr, GCS).

## Running the app

1. Open this project in R.
2. Install the required packages (see `library()` calls at the top of
   [app.R](app.R)) if you don't have them already.
3. Run the app, e.g. from an R console:

   ```r
   shiny::runApp()
   ```

