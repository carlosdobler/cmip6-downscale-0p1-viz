# Utility functions for Climate Data Comparison Dashboard

library(reticulate)
library(arrow)
library(stars)
library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)
library(colorspace)
library(stringr)
library(patchwork)
library(lubridate)
library(slider)
library(ggrepel)

# Ensure reticulate uses an ephemeral environment without hardcoding a virtualenv
py_require(c("xarray", "gcsfs", "zarr", "dask", "numpy", "pandas"))

# Top-level Python modules and filesystem handle for daily zarr stores
xr <- import("xarray", delay_load = TRUE)
gcsfs <- import("gcsfs", delay_load = TRUE)
np <- import("numpy", delay_load = TRUE)
fs <- gcsfs$GCSFileSystem()

# Read vector parquet directly from GCS into sf via arrow
read_vector_sf <- function(path) {
  df <- arrow::read_parquet(path)
  sf::st_sf(
    df |> dplyr::select(-geometry),
    geometry = sf::st_as_sfc(df$geometry),
    crs = 4326
  )
}

# Find latest GCM version directory on GCS
get_latest_gcm_version <- function(prefix) {
  tryCatch(
    {
      vers <- fs$ls(prefix)
      if (length(vers) > 0) {
        vers |>
          sort() |>
          tail(1)
      } else {
        NULL
      }
    },
    error = function(e) NULL
  )
}

# Open GCM dataset across historical and/or ssp585
open_gcm_dataset <- function(
  inst_hist,
  inst_ssp,
  model_name,
  ensemble,
  grid,
  var_name,
  start_year,
  end_year
) {
  datasets <- list()

  if (start_year <= 2014) {
    hist_prefix <- str_glue(
      "cmip6/CMIP6/CMIP/{inst_hist}/{model_name}/historical/{ensemble}/day/{var_name}/{grid}"
    )
    latest <- get_latest_gcm_version(hist_prefix)
    if (!is.null(latest)) {
      ds_h <- xr$open_zarr(fs$get_mapper(latest), chunks = "auto")
      datasets <- c(datasets, list(ds_h))
    }
  }

  if (end_year >= 2015) {
    ssp_prefix <- str_glue(
      "cmip6/CMIP6/ScenarioMIP/{inst_ssp}/{model_name}/ssp585/{ensemble}/day/{var_name}/{grid}"
    )
    latest <- get_latest_gcm_version(ssp_prefix)
    if (!is.null(latest)) {
      ds_s <- xr$open_zarr(fs$get_mapper(latest), chunks = "auto")
      datasets <- c(datasets, list(ds_s))
    }
  }

  ds <- if (length(datasets) == 1) {
    datasets[[1]]
  } else if (length(datasets) > 1) {
    xr$concat(datasets, dim = "time")
  } else {
    return(NULL)
  }

  # Standardize longitude to -180..180 if needed
  if ("lon" %in% names(ds)) {
    lon_max <- as.numeric(ds$lon$max()$values)
    if (lon_max > 180) {
      lon_vals <- as.numeric(ds$lon$values)
      new_lon <- ((lon_vals + 180) %% 360) - 180
      ds <- ds$assign_coords(lon = new_lon)$sortby("lon")
    }
  }

  # Standardize dimension names to latitude and longitude
  rename_list <- list()
  if ("lat" %in% names(ds)) {
    rename_list$lat <- "latitude"
  }
  if ("lon" %in% names(ds)) {
    rename_list$lon <- "longitude"
  }
  if (length(rename_list) > 0) {
    ds <- ds$rename(rename_list)
  }

  ds
}

# Slice and collect data cubes
slice_footprint <- function(
  da,
  lat_c,
  lon_c,
  start_date,
  end_date,
  span_deg = FOOTPRINT_CELLS * GRID_RES,
  margin = 0.01
) {
  lat_vals <- da$latitude$values
  lat_asc <- lat_vals[1] < lat_vals[length(lat_vals)]

  lat_slice <- if (lat_asc) {
    import_builtins()$slice(
      lat_c - span_deg - margin,
      lat_c + span_deg + margin
    )
  } else {
    import_builtins()$slice(
      lat_c + span_deg + margin,
      lat_c - span_deg - margin
    )
  }

  lon_slice <- import_builtins()$slice(
    lon_c - span_deg - margin,
    lon_c + span_deg + margin
  )
  time_slice <- import_builtins()$slice(start_date, end_date)

  da$sel(
    latitude = lat_slice,
    longitude = lon_slice,
    time = time_slice
  )$compute()
}


# Load vector layers from GCS parquet
load_vectors <- function() {
  admin_sf <- read_vector_sf(VECTOR_PATHS$admin)
  pop_sf <- read_vector_sf(VECTOR_PATHS$population)

  list(admin = admin_sf, cities = pop_sf)
}

# Load full climate footprint (21 years centered on year_c)
load_climate_footprint <- function(var_key, model_key, lon_c, lat_c, year_c) {
  v_cfg <- VARS_CONFIG[[var_key]]
  m_cfg <- MODELS_CONFIG[[model_key]]

  start_year <- year_c - 10
  end_year <- year_c + 10
  start_date <- str_glue("{start_year}-01-01")
  end_date <- str_glue("{end_year}-12-31")

  # 1. Downscaled Data
  down_store_name <- str_glue(
    "{v_cfg$cmip6_var}_{m_cfg$model_name}_ww-isimip_ssp585_day.zarr"
  )
  down_path <- str_glue(
    "{BUCKET}/cmip6_downscaled_woodwell/daily/{v_cfg$cmip6_var}/{down_store_name}"
  )
  ds_down <- xr$open_zarr(
    fs$get_mapper(down_path),
    chunks = "auto"
  )
  down_var <- ds_down[[v_cfg$cmip6_var]]

  # 2. ERA5-Land Data (rename dimensions to latitude and longitude at loading)
  era5_path <- str_glue(
    "{BUCKET}/era5_land/daily_aggregates/{v_cfg$era5_store}"
  )
  ds_era5 <- xr$open_zarr(
    fs$get_mapper(era5_path),
    chunks = "auto"
  )
  era5_var <- ds_era5[[v_cfg$era5_var]]$rename(list(
    y = "latitude",
    x = "longitude"
  ))

  # 3. Driving GCM Data (already standardized to latitude and longitude in open_gcm_dataset)
  ds_gcm <- open_gcm_dataset(
    m_cfg$institution_hist,
    m_cfg$institution_ssp,
    m_cfg$model_name,
    m_cfg$ensemble,
    m_cfg$grid,
    v_cfg$cmip6_var,
    as.integer(start_year),
    as.integer(end_year)
  )
  gcm_var <- ds_gcm[[v_cfg$cmip6_var]]

  # Slicing step applied to all three datasets
  sub_down <- slice_footprint(
    down_var,
    lat_c,
    lon_c,
    start_date,
    end_date
  )

  sub_era5 <- slice_footprint(
    era5_var,
    lat_c,
    lon_c,
    start_date,
    end_date
  )

  sub_gcm <- slice_footprint(
    gcm_var,
    lat_c,
    lon_c,
    start_date,
    end_date,
    margin = 2.5
  )

  # Compute 2D climatological means over time
  clim_down_da <- sub_down$mean(dim = "time")
  clim_era5_da <- sub_era5$mean(dim = "time")
  clim_gcm_da <- sub_gcm$mean(dim = "time")

  # Regrid GCM 2D mean to downscaled grid (dimensions already match!)
  clim_gcm_interp <- clim_gcm_da$interp(
    latitude = clim_down_da$latitude,
    longitude = clim_down_da$longitude,
    method = "nearest"
  )

  # Apply unit conversions in xarray
  if (var_key == "pr") {
    clim_down_da <- clim_down_da * 86400
    clim_era5_da <- clim_era5_da * 1000
    clim_gcm_interp <- clim_gcm_interp * 86400
  } else if (var_key == "rsds") {
    clim_era5_da <- clim_era5_da / 86400
  }

  # Calculate 2D bias in xarray
  if (v_cfg$diff_type == "relative") {
    denom_threshold <- if (var_key == "pr") 0.1 else 1e-4
    denom_era5 <- xr$where(
      np$abs(clim_era5_da) < denom_threshold,
      np$nan,
      clim_era5_da
    )
    denom_gcm <- xr$where(
      np$abs(clim_gcm_interp) < denom_threshold,
      np$nan,
      clim_gcm_interp
    )
    bias_era5_da <- 100 * (clim_down_da - clim_era5_da) / denom_era5
    bias_gcm_da <- 100 * (clim_down_da - clim_gcm_interp) / denom_gcm
  } else {
    bias_era5_da <- clim_down_da - clim_era5_da
    bias_gcm_da <- clim_down_da - clim_gcm_interp
  }

  # Convert xarray DataArrays directly to tibbles
  # Use r_to_py(convert = FALSE) to prevent reticulate from eagerly
  # converting to an R data frame before calling reset_index().
  # This ensures coordinate indices (latitude, longitude) become regular
  # columns before py_to_r() converts to R.
  df_era5 <- r_to_py(bias_era5_da, convert = FALSE)$to_dataframe(
    name = "bias"
  )$reset_index() |>
    py_to_r() |>
    tibble::as_tibble() |>
    dplyr::select(latitude, longitude, bias)

  df_gcm <- r_to_py(bias_gcm_da, convert = FALSE)$to_dataframe(
    name = "bias"
  )$reset_index() |>
    py_to_r() |>
    tibble::as_tibble() |>
    dplyr::select(latitude, longitude, bias)

  list(
    center_lon = lon_c,
    center_lat = lat_c,
    df_era5 = df_era5,
    df_gcm = df_gcm,
    sub_down = sub_down,
    sub_era5 = sub_era5,
    sub_gcm = sub_gcm,
    var_key = var_key,
    model_key = model_key
  )
}


# Render Map 1 or Map 2

fortify <- function(vect) {
  vect |>
    st_cast("MULTIPOLYGON") |>
    st_coordinates() |>
    as_tibble() |>
    mutate(L = paste0(L1, "_", L2, "_", L3))
}

plot_bias_map <- function(
  df_bias,
  curr_lon,
  curr_lat,
  title,
  diff_units,
  diff_type,
  vectors
) {
  bbox <- sf::st_bbox(
    c(
      xmin = min(df_bias$longitude),
      ymin = min(df_bias$latitude),
      xmax = max(df_bias$longitude),
      ymax = max(df_bias$latitude)
    ),
    crs = 4326
  )

  cities_c <- tryCatch(
    sf::st_crop(vectors$cities, bbox) |> dplyr::filter(POP_MAX >= MIN_CITY_POP),
    error = function(e) vectors$cities |> dplyr::filter(POP_MAX >= MIN_CITY_POP)
  )

  scale_lims <-
    df_bias |>
    pull(bias) |>
    quantile(c(0.05, 0.95), na.rm = T)

  # legend_label <- str_glue("Bias ({diff_units})")

  p <-
    ggplot() +
    geom_raster(data = df_bias, aes(longitude, latitude, fill = bias)) +
    scale_fill_binned_diverging(
      palette = "Blue-Red 3",
      n.breaks = 9,
      limits = c(scale_lims[1], scale_lims[2]),
      oob = scales::squish,
      name = str_glue(" {diff_units}"),
      na.value = "transparent",
      guide = guide_colorsteps(barheight = 0.6, barwidth = 18)
    ) +
    geom_path(
      data = fortify(vectors$admin),
      aes(X, Y, group = L),
      color = "#222222",
      linewidth = 0.45
    ) +
    coord_equal(
      expand = F,
      xlim = c(min(df_bias$longitude), max(df_bias$longitude)),
      ylim = c(min(df_bias$latitude), max(df_bias$latitude))
    )

  if (nrow(cities_c) > 0) {
    cities_df <- bind_cols(
      st_drop_geometry(cities_c),
      st_coordinates(cities_c)
    )
    p <- p +
      geom_point(
        data = cities_df,
        aes(X, Y),
        shape = 21,
        color = "black",
        fill = "white",
        # fill = scales::alpha("white", 0.7),
        size = 2,
        # stroke = 0.7
      ) +
      geom_label_repel(
        data = cities_df,
        aes(x = X, y = Y, label = NAME),
        size = 3.2,
        alpha = 0.7,
        # linewidth = 0
      )
  }

  p +
    geom_point(
      aes(x = curr_lon, y = curr_lat),
      shape = 3,
      size = 5,
      stroke = 1.3,
      color = "#111111"
    ) +
    labs(title = title, x = NULL, y = NULL) +
    theme(
      # plot.title = element_text(face = "bold", hjust = 0.5, size = 13),
      legend.position = "bottom",
      legend.ticks = element_line(color = "white", linewidth = 1),
      legend.ticks.length = rel(0.6),
      legend.title.position = "right"
      # legend.key.width = unit(1.8, "cm"),
      # legend.key.height = unit(0.35, "cm")
    )
}


# Extract 21-year time series for single location into tidy tibble (< 5 ms)
extract_point_data <- function(cache, lon, lat) {
  var_key <- cache$var_key
  v_cfg <- VARS_CONFIG[[var_key]]

  # In-memory slice from precomputed DataArrays
  ts_down_da <- cache$sub_down$sel(
    longitude = lon,
    latitude = lat,
    method = "nearest"
  )
  ts_era5_da <- cache$sub_era5$sel(
    longitude = lon,
    latitude = lat,
    method = "nearest"
  )
  ts_gcm_da <- cache$sub_gcm$sel(
    longitude = lon,
    latitude = lat,
    method = "nearest"
  )

  v_down <- as.numeric(ts_down_da$values)
  v_era5 <- as.numeric(ts_era5_da$values)
  v_gcm <- as.numeric(ts_gcm_da$values)

  # Unit conversions
  if (var_key == "pr") {
    v_down <- v_down * 86400
    v_era5 <- v_era5 * 1000
    v_gcm <- v_gcm * 86400
  } else if (var_key == "rsds") {
    v_era5 <- v_era5 / 86400
  }

  times <- as.Date(ts_down_da$time$values)
  n_pts <- min(length(times), length(v_down), length(v_era5), length(v_gcm))

  tibble::tibble(
    date = times[1:n_pts],
    doy = lubridate::yday(times[1:n_pts]),
    month = lubridate::month(times[1:n_pts]),
    season = dplyr::case_when(
      month %in% c(12, 1, 2) ~ "DJF",
      month %in% c(3, 4, 5) ~ "MAM",
      month %in% c(6, 7, 8) ~ "JJA",
      month %in% c(9, 10, 11) ~ "SON"
    ),
    Downscaled = v_down[1:n_pts],
    `ERA5-Land` = v_era5[1:n_pts],
    GCM = v_gcm[1:n_pts]
  ) |>
    tidyr::pivot_longer(
      cols = c(Downscaled, `ERA5-Land`, GCM),
      names_to = "source",
      values_to = "value"
    ) |>
    dplyr::mutate(
      source = factor(source, levels = c("Downscaled", "ERA5-Land", "GCM"))
    )
}

# Render Mean Annual Cycle Plot
plot_annual_cycle <- function(df_point, var_key, units) {
  v_cfg <- VARS_CONFIG[[var_key]]

  df_proc <- if (v_cfg$low_snr) {
    df_point |>
      dplyr::group_by(source) |>
      dplyr::mutate(
        value = slider::slide_dbl(
          value,
          mean,
          na.rm = TRUE,
          .before = 14,
          .after = 15,
          .complete = TRUE
        )
      ) |>
      dplyr::ungroup()
  } else {
    df_point
  }

  df_summary <- df_proc |>
    dplyr::group_by(source, doy) |>
    dplyr::summarize(
      mean_val = mean(value, na.rm = TRUE),
      q25 = quantile(value, 0.25, na.rm = TRUE),
      q75 = quantile(value, 0.75, na.rm = TRUE),
      .groups = "drop"
    )

  palette_colors <- c(
    "Downscaled" = "#E16A86",
    "ERA5-Land" = "#50A315",
    "GCM" = "#009ADE"
  )

  # sub_note <- if (v_cfg$low_snr) {
  #   "(30-day running average applied)"
  # } else {
  #   ""
  # }

  ggplot(df_summary, aes(x = doy, color = source, fill = source)) +
    geom_ribbon(aes(ymin = q25, ymax = q75), alpha = 0.22, color = NA) +
    geom_line(aes(y = mean_val), linewidth = 0.9) +
    scale_color_manual(values = palette_colors) +
    scale_fill_manual(values = palette_colors) +
    scale_x_continuous(
      breaks = c(1, 32, 60, 91, 121, 152, 182, 213, 244, 274, 305, 335),
      labels = month.abb
    ) +
    labs(
      # title = str_glue("Mean Annual Cycle {sub_note}"),
      x = NULL,
      y = units,
      color = "Source",
      fill = "Source"
    ) +
    theme(
      # plot.title = element_text(face = "bold", hjust = 0.5),
      legend.position = "bottom"
    ) +
    coord_cartesian(expand = F)
}

# Render Statistical Distributions (Annual + 4 Seasonal)
plot_distributions <- function(df_point, var_key, units) {
  v_cfg <- VARS_CONFIG[[var_key]]
  is_pr <- var_key == "pr"

  palette_colors <- c(
    "Downscaled" = "#E16A86",
    "ERA5-Land" = "#50A315",
    "GCM" = "#009ADE"
  )

  # Layout: Annual on top spanning 4 columns, 2x2 seasonal grid below
  design <- "
    #AAAA#
    BBBCCC
    DDDEEE
    "

  if (is_pr) {
    dry_summary <- df_point |>
      dplyr::group_by(source) |>
      dplyr::summarize(
        p_dry = round(mean(value < 1.0, na.rm = TRUE) * 100, 1),
        .groups = "drop"
      )

    # dry_caption <- str_glue(
    #   "Dry days (< 1 mm/d): {paste0(dry_summary$source, ': ', dry_summary$p_dry, '%', collapse = ' | ')}"
    # )

    calc_ccdf <- function(d) {
      d |>
        dplyr::group_by(source) |>
        dplyr::group_modify(\(x, ...) {
          n_total <- nrow(x)
          wet <- x |>
            dplyr::filter(value >= 1.0) |>
            dplyr::arrange(value)

          if (nrow(wet) == 0) {
            return(tibble::tibble(value = numeric(), ccdf = numeric()))
          }

          wet <- wet |>
            dplyr::mutate(
              ccdf = (dplyr::n() - dplyr::row_number() + 1) / n_total
            )

          if (wet$value[1] > 1.0) {
            wet <- tibble::add_row(
              wet,
              value = 1.0,
              ccdf = nrow(wet) / n_total,
              .before = 1
            )
          }
          wet
        }) |>
        dplyr::ungroup()
    }

    df_ann_ccdf <- calc_ccdf(df_point)

    p_ann <- ggplot(df_ann_ccdf, aes(x = value, y = ccdf, color = source)) +
      geom_step(linewidth = 0.85) +
      scale_x_log10(expand = F) +
      scale_y_continuous(labels = scales::percent_format()) +
      scale_color_manual(values = palette_colors) +
      labs(
        title = "Annual CCDF",
        x = units,
        y = "P(X \u2265 x)",
        color = "Source"
      )

    seasons <- c("DJF", "MAM", "JJA", "SON")
    p_seasons <- purrr::map(seasons, function(s) {
      df_s <- df_point |>
        dplyr::filter(season == s) |>
        calc_ccdf()
      ggplot(df_s, aes(x = value, y = ccdf, color = source)) +
        geom_step(linewidth = 0.85) +
        scale_x_log10(expand = F) +
        scale_y_continuous(labels = scales::percent_format()) +
        scale_color_manual(values = palette_colors) +
        labs(
          title = s,
          x = units,
          y = "P(X \u2265 x)",
          color = "Source"
        )
    })

    (p_ann +
      p_seasons[[1]] +
      p_seasons[[2]] +
      p_seasons[[3]] +
      p_seasons[[4]]) +
      plot_layout(
        design = design,
        axis_titles = "collect",
        guides = "collect",
        heights = c(1.5, 1, 1)
      ) &
      theme(legend.position = "bottom")
  } else {
    p_ann <- ggplot(df_point, aes(x = value, color = source)) +
      stat_ecdf(geom = "step", linewidth = 0.85) +
      scale_y_continuous(labels = scales::percent_format()) +
      scale_x_continuous(expand = F) +
      scale_color_manual(values = palette_colors) +
      labs(
        title = "Annual eCDF",
        x = units,
        y = "Cumulative Probability",
        color = "Source"
      )

    seasons <- c("DJF", "MAM", "JJA", "SON")
    p_seasons <- purrr::map(seasons, function(s) {
      df_s <- df_point |> dplyr::filter(season == s)
      ggplot(df_s, aes(x = value, color = source)) +
        stat_ecdf(geom = "step", linewidth = 0.85) +
        scale_y_continuous(labels = scales::percent_format()) +
        scale_x_continuous(expand = F) +
        scale_color_manual(values = palette_colors) +
        labs(
          title = s,
          x = units,
          y = "Cumulative Probability",
          color = "Source"
        )
    })

    (p_ann +
      p_seasons[[1]] +
      p_seasons[[2]] +
      p_seasons[[3]] +
      p_seasons[[4]]) +
      plot_layout(
        design = design,
        axis_titles = "collect",
        guides = "collect",
        heights = c(1.5, 1, 1)
      ) &
      theme(legend.position = "bottom")
  }
}
