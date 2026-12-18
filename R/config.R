# Configuration for Climate Data Comparison Dashboard

library(stringr)

BUCKET <- "clim_data_reg_useast1"
FOOTPRINT_CELLS <- 60
GRID_RES <- 0.1
MIN_CITY_POP <- 1000000

# Number of dask threads used when reading zarr data (I/O-bound, so this can
# exceed the number of CPU cores)
DASK_NUM_WORKERS <- 8

# Model registry
MODELS_CONFIG <- list(
  "MPI-ESM1-2-HR" = list(
    model_name = "MPI-ESM1-2-HR",
    institution_hist = "MPI-M",
    institution_ssp = "DKRZ",
    ensemble = "r1i1p1f1",
    grid = "gn"
  ),
  "GFDL-ESM4" = list(
    model_name = "GFDL-ESM4",
    institution_hist = "NOAA-GFDL",
    institution_ssp = "NOAA-GFDL",
    ensemble = "r1i1p1f1",
    grid = "gr1"
  ),
  "IPSL-CM6A-LR" = list(
    model_name = "IPSL-CM6A-LR",
    institution_hist = "IPSL",
    institution_ssp = "IPSL",
    ensemble = "r1i1p1f1",
    grid = "gr"
  ),
  "MRI-ESM2-0" = list(
    model_name = "MRI-ESM2-0",
    institution_hist = "MRI",
    institution_ssp = "MRI",
    ensemble = "r1i1p1f1",
    grid = "gn"
  ),
  "UKESM1-0-LL" = list(
    model_name = "UKESM1-0-LL",
    institution_hist = "MOHC",
    institution_ssp = "MOHC",
    ensemble = "r1i1p1f2",
    grid = "gn"
  )
)

# Variable specifications
VARS_CONFIG <- list(
  "tas" = list(
    label = "Mean Temperature",
    units = "K",
    diff_units = "K",
    diff_type = "absolute",
    era5_store = "temperature_2m.zarr",
    era5_var = "temperature_2m",
    cmip6_var = "tas",
    low_snr = FALSE
  ),
  "tasmax" = list(
    label = "Max Temperature",
    units = "K",
    diff_units = "K",
    diff_type = "absolute",
    era5_store = "temperature_2m_max.zarr",
    era5_var = "temperature_2m_max",
    cmip6_var = "tasmax",
    low_snr = FALSE
  ),
  "tasmin" = list(
    label = "Min Temperature",
    units = "K",
    diff_units = "K",
    diff_type = "absolute",
    era5_store = "temperature_2m_min.zarr",
    era5_var = "temperature_2m_min",
    cmip6_var = "tasmin",
    low_snr = FALSE
  ),
  "pr" = list(
    label = "Precipitation",
    units = "mm/day",
    diff_units = "%",
    diff_type = "relative",
    era5_store = "total_precipitation_sum.zarr",
    era5_var = "total_precipitation_sum",
    cmip6_var = "pr",
    low_snr = TRUE
  ),
  "hurs" = list(
    label = "Relative Humidity",
    units = "%",
    diff_units = "%",
    diff_type = "absolute",
    era5_store = "relative_humidity.zarr",
    era5_var = "relative_humidity",
    cmip6_var = "hurs",
    low_snr = FALSE
  ),
  "rsds" = list(
    label = "Downward Solar Radiation",
    units = "W/m\u00b2",
    diff_units = "%",
    diff_type = "relative",
    era5_store = "surface_solar_radiation_downwards_sum.zarr",
    era5_var = "surface_solar_radiation_downwards_sum",
    cmip6_var = "rsds",
    low_snr = FALSE
  ),
  "sfcwind" = list(
    label = "Wind Speed",
    units = "m/s",
    diff_units = "%",
    diff_type = "relative",
    era5_store = "wind_speed_10m.zarr",
    era5_var = "wind_speed",
    cmip6_var = "sfcwind",
    low_snr = FALSE
  )
)

# Vector layer parquet paths (direct gs:// URIs for arrow)
VECTOR_PATHS <- list(
  admin = str_glue(
    "gs://{BUCKET}/misc_data/admin_units/admin_0_countries.parquet"
  ),
  coastline = str_glue("gs://{BUCKET}/misc_data/physical/coastline.parquet"),
  population = str_glue(
    "gs://{BUCKET}/misc_data/population/populated_places.parquet"
  )
)
