# Climate Data Comparison Dashboard
# Evaluation of downscaled climate models against ERA5-Land and driving GCMs

library(shiny)
library(bslib)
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

source("R/config.R")
source("R/utils.R")

ui <- page_fluid(
  theme = bs_theme(version = 5, bootswatch = "flatly"),

  # Custom CSS for loading spinner and notification
  tags$head(
    tags$style(HTML(
      "
      /* Center and style loading notification */
      #shiny-notification-panel {
        position: fixed !important;
        top: 50% !important;
        left: 50% !important;
        transform: translate(-50%, -50%) !important;
        bottom: auto !important;
        right: auto !important;
        width: auto !important;
        min-width: 320px !important;
        max-width: 460px !important;
        z-index: 99999 !important;
      }
      .shiny-notification {
        border-radius: 12px !important;
        box-shadow: 0 8px 30px rgba(0, 0, 0, 0.22) !important;
        padding: 20px 26px !important;
        background-color: #ffffff !important;
        color: #2c3e50 !important;
        border: 1px solid #dee2e6 !important;
      }
      .shiny-notification-close {
        display: none !important;
      }
      /* Hide progress bar */
      .shiny-notification .progress {
        display: none !important;
      }
      /* Spinning circle indicator */
      .shiny-notification-message {
        display: flex !important;
        align-items: center !important;
        font-weight: 600 !important;
        font-size: 1.05rem !important;
      }
      .shiny-notification-message::before {
        content: '' !important;
        display: inline-block !important;
        width: 1.8rem !important;
        height: 1.8rem !important;
        min-width: 1.8rem !important;
        margin-right: 14px !important;
        border: 3.5px solid #e9ecef !important;
        border-top-color: #3498db !important;
        border-radius: 50% !important;
        animation: shiny-spin-circle 0.8s linear infinite !important;
      }
      @keyframes shiny-spin-circle {
        0% { transform: rotate(0deg); }
        100% { transform: rotate(360deg); }
      }
      .shiny-notification-detail {
        margin-left: 2.7rem !important;
        color: #6c757d !important;
        font-size: 0.9rem !important;
        margin-top: 5px !important;
      }
    "
    ))
  ),

  # Title Header
  div(
    style = "text-align: center; margin-top: 15px; margin-bottom: 20px;",
    h2(
      "Climate Model Evaluation Dashboard",
      style = "font-weight: 700; color: #2c3e50;"
    ),
    p(
      "Compare downscaled CMIP6 projections against ERA5-Land reanalysis and raw GCM simulations",
      style = "color: #7f8c8d; font-size: 1.1em;"
    )
  ),

  # Section 1: Selection Bar
  card(
    card_header("1. Selection & Parameters", style = "font-weight: 600;"),
    card_body(
      layout_columns(
        col_widths = c(3, 3, 2, 2, 2),
        selectInput(
          "variable",
          "Climate Variable",
          choices = setNames(
            names(VARS_CONFIG),
            purrr::map_chr(VARS_CONFIG, "label")
          ),
          selected = "tas"
        ),
        selectInput(
          "model",
          "Climate Model",
          choices = names(MODELS_CONFIG),
          selected = "MPI-ESM1-2-HR"
        ),
        numericInput(
          "lon",
          "Longitude (x)",
          value = 8.2,
          step = 0.1,
          min = -180,
          max = 180
        ),
        numericInput(
          "lat",
          "Latitude (y)",
          value = 46.0,
          step = 0.1,
          min = -90,
          max = 90
        ),
        numericInput(
          "central_year",
          "Central Year",
          value = 1995,
          min = 1980,
          max = 2015,
          step = 1
        )
      ),
      div(
        style = "display: flex; justify-content: flex-end; margin-top: 10px;",
        actionButton(
          "load_data",
          "Load data",
          class = "btn-primary btn-lg",
          icon = icon("cloud-arrow-down")
        )
      )
    )
  ),

  # Section 2: Mean Bias Maps & Directional Controls
  card(
    card_header(
      "2. Climatological Mean Bias (21-Year Average)",
      style = "font-weight: 600;"
    ),
    card_body(
      layout_columns(
        col_widths = c(5, 5, 2),
        div(
          plotOutput("map_era5", height = "580px")
        ),
        div(
          plotOutput("map_gcm", height = "580px")
        ),
        div(
          style = "display: flex; flex-direction: column; align-items: center; justify-content: center; height: 100%; padding: 15px 10px; background-color: #f8f9fa; border-radius: 8px; border: 1px solid #e9ecef;",
          h5(
            "Nudge Location",
            style = "font-weight: 600; margin-bottom: 4px; color: #495057;"
          ),
          p(
            "Inner: 0.1\u00b0 | Outer: 0.5\u00b0",
            style = "font-size: 0.8em; color: #6c757d; text-align: center; margin-bottom: 15px;"
          ),

          # 5x5 Directional Cross Layout
          div(
            style = "display: grid; grid-template-columns: repeat(5, 30px); grid-template-rows: repeat(5, 30px); gap: 3px; justify-content: center; align-items: center;",
            # North 5 (outer)
            div(
              style = "grid-column: 3; grid-row: 1;",
              uiOutput("btn_north_5_ui")
            ),
            # North 1 (inner)
            div(
              style = "grid-column: 3; grid-row: 2;",
              uiOutput("btn_north_ui")
            ),
            # West 5 (outer)
            div(
              style = "grid-column: 1; grid-row: 3;",
              uiOutput("btn_west_5_ui")
            ),
            # West 1 (inner)
            div(
              style = "grid-column: 2; grid-row: 3;",
              uiOutput("btn_west_ui")
            ),
            # Center target
            div(
              style = "grid-column: 3; grid-row: 3; text-align: center; color: #adb5bd; font-size: 1.1rem;",
              icon("crosshairs")
            ),
            # East 1 (inner)
            div(
              style = "grid-column: 4; grid-row: 3;",
              uiOutput("btn_east_ui")
            ),
            # East 5 (outer)
            div(
              style = "grid-column: 5; grid-row: 3;",
              uiOutput("btn_east_5_ui")
            ),
            # South 1 (inner)
            div(
              style = "grid-column: 3; grid-row: 4;",
              uiOutput("btn_south_ui")
            ),
            # South 5 (outer)
            div(
              style = "grid-column: 3; grid-row: 5;",
              uiOutput("btn_south_5_ui")
            )
          )
        )
      )
    )
  ),

  # Section 3: Mean Annual Cycle
  card(
    card_header(
      "3. Mean Annual Cycle (Selected Location)",
      style = "font-weight: 600;"
    ),
    card_body(
      div(
        style = "width: 70%; max-width: 100%; margin: 0 auto;",
        plotOutput("plot_annual_cycle", height = "430px")
      )
    )
  ),

  # Section 4: Statistical Distributions
  card(
    card_header(
      "4. Statistical Distributions (Selected Location)",
      style = "font-weight: 600;"
    ),
    card_body(
      div(
        style = "width: 70%; max-width: 100%; margin: 0 auto;",
        plotOutput("plot_distributions", height = "750px")
      )
    )
  ),

  div(style = "height: 30px;")
)

server <- function(input, output, session) {
  # Reactive State
  rv <- reactiveValues(
    vectors = NULL,
    footprint = NULL,
    curr_lon = 8.2,
    curr_lat = 46.0,
    offset_x = 0L,
    offset_y = 0L,
    pt_data = NULL
  )

  # Load vector shapefiles once at session startup
  observe({
    if (is.null(rv$vectors)) {
      withProgress(
        message = "Initializing background vector layers...",
        value = 0.5,
        {
          rv$vectors <- load_vectors()
        }
      )
    }
  })

  # Load Climate Footprint when clicking "Load data"
  observeEvent(input$load_data, {
    req(input$variable, input$model, input$lon, input$lat, input$central_year)

    # Snap coordinates to 0.1 degree
    lon_c <- round(input$lon, 1)
    lat_c <- round(input$lat, 1)
    year_c <- as.integer(input$central_year)

    withProgress(
      message = "Loading climate data from cloud stores...",
      # detail = "Downloading 21-year footprint...",
      value = 0.3,
      {
        fp <- load_climate_footprint(
          var_key = input$variable,
          model_key = input$model,
          lon_c = lon_c,
          lat_c = lat_c,
          year_c = year_c
        )

        incProgress(0.5, detail = "Extracting location time series...")

        rv$footprint <- fp
        rv$curr_lon <- lon_c
        rv$curr_lat <- lat_c
        rv$offset_x <- 0L
        rv$offset_y <- 0L

        rv$pt_data <- extract_point_data(fp, lon_c, lat_c)
      }
    )
  })

  # Directional Nudge: 1 Grid Cell (0.1°)
  observeEvent(input$btn_north, {
    req(rv$footprint)
    if (rv$offset_y < FOOTPRINT_CELLS) {
      rv$offset_y <- rv$offset_y + 1L
      new_lat <- round(rv$footprint$center_lat + rv$offset_y * GRID_RES, 1)
      rv$curr_lat <- new_lat
      updateNumericInput(session, "lat", value = new_lat)
      rv$pt_data <- extract_point_data(rv$footprint, rv$curr_lon, new_lat)
    }
  })

  observeEvent(input$btn_south, {
    req(rv$footprint)
    if (rv$offset_y > -FOOTPRINT_CELLS) {
      rv$offset_y <- rv$offset_y - 1L
      new_lat <- round(rv$footprint$center_lat + rv$offset_y * GRID_RES, 1)
      rv$curr_lat <- new_lat
      updateNumericInput(session, "lat", value = new_lat)
      rv$pt_data <- extract_point_data(rv$footprint, rv$curr_lon, new_lat)
    }
  })

  observeEvent(input$btn_west, {
    req(rv$footprint)
    if (rv$offset_x > -FOOTPRINT_CELLS) {
      rv$offset_x <- rv$offset_x - 1L
      new_lon <- round(rv$footprint$center_lon + rv$offset_x * GRID_RES, 1)
      rv$curr_lon <- new_lon
      updateNumericInput(session, "lon", value = new_lon)
      rv$pt_data <- extract_point_data(rv$footprint, new_lon, rv$curr_lat)
    }
  })

  observeEvent(input$btn_east, {
    req(rv$footprint)
    if (rv$offset_x < FOOTPRINT_CELLS) {
      rv$offset_x <- rv$offset_x + 1L
      new_lon <- round(rv$footprint$center_lon + rv$offset_x * GRID_RES, 1)
      rv$curr_lon <- new_lon
      updateNumericInput(session, "lon", value = new_lon)
      rv$pt_data <- extract_point_data(rv$footprint, new_lon, rv$curr_lat)
    }
  })

  # Directional Nudge: 5 Grid Cells (0.5°)
  observeEvent(input$btn_north_5, {
    req(rv$footprint)
    if (rv$offset_y < FOOTPRINT_CELLS) {
      rv$offset_y <- min(rv$offset_y + 5L, as.integer(FOOTPRINT_CELLS))
      new_lat <- round(rv$footprint$center_lat + rv$offset_y * GRID_RES, 1)
      rv$curr_lat <- new_lat
      updateNumericInput(session, "lat", value = new_lat)
      rv$pt_data <- extract_point_data(rv$footprint, rv$curr_lon, new_lat)
    }
  })

  observeEvent(input$btn_south_5, {
    req(rv$footprint)
    if (rv$offset_y > -FOOTPRINT_CELLS) {
      rv$offset_y <- max(rv$offset_y - 5L, -as.integer(FOOTPRINT_CELLS))
      new_lat <- round(rv$footprint$center_lat + rv$offset_y * GRID_RES, 1)
      rv$curr_lat <- new_lat
      updateNumericInput(session, "lat", value = new_lat)
      rv$pt_data <- extract_point_data(rv$footprint, rv$curr_lon, new_lat)
    }
  })

  observeEvent(input$btn_west_5, {
    req(rv$footprint)
    if (rv$offset_x > -FOOTPRINT_CELLS) {
      rv$offset_x <- max(rv$offset_x - 5L, -as.integer(FOOTPRINT_CELLS))
      new_lon <- round(rv$footprint$center_lon + rv$offset_x * GRID_RES, 1)
      rv$curr_lon <- new_lon
      updateNumericInput(session, "lon", value = new_lon)
      rv$pt_data <- extract_point_data(rv$footprint, new_lon, rv$curr_lat)
    }
  })

  observeEvent(input$btn_east_5, {
    req(rv$footprint)
    if (rv$offset_x < FOOTPRINT_CELLS) {
      rv$offset_x <- min(rv$offset_x + 5L, as.integer(FOOTPRINT_CELLS))
      new_lon <- round(rv$footprint$center_lon + rv$offset_x * GRID_RES, 1)
      rv$curr_lon <- new_lon
      updateNumericInput(session, "lon", value = new_lon)
      rv$pt_data <- extract_point_data(rv$footprint, new_lon, rv$curr_lat)
    }
  })

  # Dynamic D-Pad UI: 1-cell buttons (solid triangle arrows)
  output$btn_north_ui <- renderUI({
    disabled <- is.null(rv$footprint) || (rv$offset_y >= FOOTPRINT_CELLS)
    actionButton(
      "btn_north",
      label = icon("caret-up"),
      class = if (disabled) {
        "btn btn-sm btn-secondary"
      } else {
        "btn btn-sm btn-outline-primary"
      },
      style = "width: 30px; height: 30px; padding: 0; display: flex; align-items: center; justify-content: center; font-size: 0.9rem;",
      disabled = disabled,
      title = "Nudge North 1 cell (0.1\u00b0)"
    )
  })

  output$btn_south_ui <- renderUI({
    disabled <- is.null(rv$footprint) || (rv$offset_y <= -FOOTPRINT_CELLS)
    actionButton(
      "btn_south",
      label = icon("caret-down"),
      class = if (disabled) {
        "btn btn-sm btn-secondary"
      } else {
        "btn btn-sm btn-outline-primary"
      },
      style = "width: 30px; height: 30px; padding: 0; display: flex; align-items: center; justify-content: center; font-size: 0.9rem;",
      disabled = disabled,
      title = "Nudge South 1 cell (0.1\u00b0)"
    )
  })

  output$btn_west_ui <- renderUI({
    disabled <- is.null(rv$footprint) || (rv$offset_x <= -FOOTPRINT_CELLS)
    actionButton(
      "btn_west",
      label = icon("caret-left"),
      class = if (disabled) {
        "btn btn-sm btn-secondary"
      } else {
        "btn btn-sm btn-outline-primary"
      },
      style = "width: 30px; height: 30px; padding: 0; display: flex; align-items: center; justify-content: center; font-size: 0.9rem;",
      disabled = disabled,
      title = "Nudge West 1 cell (0.1\u00b0)"
    )
  })

  output$btn_east_ui <- renderUI({
    disabled <- is.null(rv$footprint) || (rv$offset_x >= FOOTPRINT_CELLS)
    actionButton(
      "btn_east",
      label = icon("caret-right"),
      class = if (disabled) {
        "btn btn-sm btn-secondary"
      } else {
        "btn btn-sm btn-outline-primary"
      },
      style = "width: 30px; height: 30px; padding: 0; display: flex; align-items: center; justify-content: center; font-size: 0.9rem;",
      disabled = disabled,
      title = "Nudge East 1 cell (0.1\u00b0)"
    )
  })

  # Dynamic D-Pad UI: 5-cell buttons (larger solid triangle arrows)
  output$btn_north_5_ui <- renderUI({
    disabled <- is.null(rv$footprint) || (rv$offset_y >= FOOTPRINT_CELLS)
    actionButton(
      "btn_north_5",
      label = icon("caret-up", style = "font-size: 1.35rem; line-height: 1;"),
      class = if (disabled) {
        "btn btn-sm btn-secondary"
      } else {
        "btn btn-sm btn-outline-primary"
      },
      style = "width: 30px; height: 30px; padding: 0; display: flex; align-items: center; justify-content: center;",
      disabled = disabled,
      title = "Nudge North 5 cells (0.5\u00b0)"
    )
  })

  output$btn_south_5_ui <- renderUI({
    disabled <- is.null(rv$footprint) || (rv$offset_y <= -FOOTPRINT_CELLS)
    actionButton(
      "btn_south_5",
      label = icon("caret-down", style = "font-size: 1.35rem; line-height: 1;"),
      class = if (disabled) {
        "btn btn-sm btn-secondary"
      } else {
        "btn btn-sm btn-outline-primary"
      },
      style = "width: 30px; height: 30px; padding: 0; display: flex; align-items: center; justify-content: center;",
      disabled = disabled,
      title = "Nudge South 5 cells (0.5\u00b0)"
    )
  })

  output$btn_west_5_ui <- renderUI({
    disabled <- is.null(rv$footprint) || (rv$offset_x <= -FOOTPRINT_CELLS)
    actionButton(
      "btn_west_5",
      label = icon("caret-left", style = "font-size: 1.35rem; line-height: 1;"),
      class = if (disabled) {
        "btn btn-sm btn-secondary"
      } else {
        "btn btn-sm btn-outline-primary"
      },
      style = "width: 30px; height: 30px; padding: 0; display: flex; align-items: center; justify-content: center;",
      disabled = disabled,
      title = "Nudge West 5 cells (0.5\u00b0)"
    )
  })

  output$btn_east_5_ui <- renderUI({
    disabled <- is.null(rv$footprint) || (rv$offset_x >= FOOTPRINT_CELLS)
    actionButton(
      "btn_east_5",
      label = icon(
        "caret-right",
        style = "font-size: 1.35rem; line-height: 1;"
      ),
      class = if (disabled) {
        "btn btn-sm btn-secondary"
      } else {
        "btn btn-sm btn-outline-primary"
      },
      style = "width: 30px; height: 30px; padding: 0; display: flex; align-items: center; justify-content: center;",
      disabled = disabled,
      title = "Nudge East 5 cells (0.5\u00b0)"
    )
  })

  # Render Map 1: Downscaled vs. ERA5-Land
  output$map_era5 <- renderPlot(
    {
      req(rv$footprint, rv$vectors)
      v_cfg <- VARS_CONFIG[[rv$footprint$var_key]]
      plot_bias_map(
        df_bias = rv$footprint$df_era5,
        curr_lon = rv$curr_lon,
        curr_lat = rv$curr_lat,
        title = "Downscaled vs. ERA5-Land Reanalysis",
        diff_units = v_cfg$diff_units,
        diff_type = v_cfg$diff_type,
        vectors = rv$vectors
      )
    },
    res = 96
  )

  # Render Map 2: Downscaled vs. GCM
  output$map_gcm <- renderPlot(
    {
      req(rv$footprint, rv$vectors)
      v_cfg <- VARS_CONFIG[[rv$footprint$var_key]]
      plot_bias_map(
        df_bias = rv$footprint$df_gcm,
        curr_lon = rv$curr_lon,
        curr_lat = rv$curr_lat,
        title = str_glue("Downscaled vs. GCM ({rv$footprint$model_key})"),
        diff_units = v_cfg$diff_units,
        diff_type = v_cfg$diff_type,
        vectors = rv$vectors
      )
    },
    res = 96
  )

  # Render Mean Annual Cycle Plot
  output$plot_annual_cycle <- renderPlot(
    {
      req(rv$pt_data, rv$footprint)
      v_cfg <- VARS_CONFIG[[rv$footprint$var_key]]
      plot_annual_cycle(
        df_point = rv$pt_data,
        var_key = rv$footprint$var_key,
        units = v_cfg$units
      )
    },
    res = 96
  )

  # Render Statistical Distributions Plot
  output$plot_distributions <- renderPlot(
    {
      req(rv$pt_data, rv$footprint)
      v_cfg <- VARS_CONFIG[[rv$footprint$var_key]]
      plot_distributions(
        df_point = rv$pt_data,
        var_key = rv$footprint$var_key,
        units = v_cfg$units
      )
    },
    res = 96
  )
}

shinyApp(ui, server)
