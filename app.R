# Climate Data Comparison Dashboard
# Evaluation of downscaled climate models against ERA5-Land and driving GCMs

library(shiny)
library(bslib)
library(leaflet)
library(htmlwidgets)
library(arrow)
library(stars)
library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)
library(ggtext)
library(colorspace)
library(stringr)
library(patchwork)
library(lubridate)
library(slider)

source("R/config.R")
source("R/utils.R")

# Fonts: static TTF instances bundled in fonts/ (Montserrat + Geist Mono, OFL),
# so the app renders identically on any machine without system installs.
# Registered with showtext for ggplot output, and served to the browser for the UI.
library(showtext)
font_add("Montserrat ExtraBold", regular = "fonts/Montserrat-ExtraBold.ttf")
font_add("Montserrat Medium", regular = "fonts/Montserrat-Medium.ttf")
font_add("Geist Mono", regular = "fonts/GeistMono-Regular.ttf")
showtext_auto()
showtext_opts(dpi = 110) # matches renderPlot(res = 110)
addResourcePath("fonts", "fonts")

# Valid "Central Year" choices: 21-year windows must fit entirely within the
# ERA5-Land record, so the earliest selectable year is (first ERA5 year + 10)
# and the latest is (last ERA5 year - 10).
era5_year_range <- get_era5_year_range()
central_year_choices <- seq(
  era5_year_range[["first_year"]] + 10,
  era5_year_range[["last_year"]] - 10
)
default_central_year <- central_year_choices[
  which.min(abs(central_year_choices - 1995))
]

# Field with the name on the left and the control on the right (section 1)
field_row <- function(label, control) {
  div(
    style = "display: flex; align-items: center; gap: 12px; margin-bottom: 12px;",
    tags$label(
      label,
      class = "control-label",
      style = "flex: 0 0 35%; margin: 0;"
    ),
    div(style = "flex: 1; min-width: 0;", control)
  )
}

ui <- page_fluid(
  theme = bs_theme(version = 5, bootswatch = "flatly"),

  # Custom CSS for loading spinner and notification
  tags$head(
    tags$style(HTML(
      "
      /* Fonts bundled in fonts/ (Montserrat and Geist Mono, OFL) */
      @font-face {
        font-family: 'Montserrat';
        font-weight: 500;
        font-style: normal;
        src: url('fonts/Montserrat-Medium.ttf') format('truetype');
      }
      @font-face {
        font-family: 'Montserrat';
        font-weight: 600;
        font-style: normal;
        src: url('fonts/Montserrat-SemiBold.ttf') format('truetype');
      }
      @font-face {
        font-family: 'Montserrat';
        font-weight: 700;
        font-style: normal;
        src: url('fonts/Montserrat-Bold.ttf') format('truetype');
      }
      @font-face {
        font-family: 'Montserrat';
        font-weight: 800;
        font-style: normal;
        src: url('fonts/Montserrat-ExtraBold.ttf') format('truetype');
      }
      @font-face {
        font-family: 'Geist Mono';
        font-weight: 400;
        font-style: normal;
        src: url('fonts/GeistMono-Regular.ttf') format('truetype');
      }
      @font-face {
        font-family: 'Geist Mono';
        font-weight: 700;
        font-style: normal;
        src: url('fonts/GeistMono-Bold.ttf') format('truetype');
      }
      @font-face {
        font-family: 'Montserrat';
        font-weight: 400;
        font-style: normal;
        src: url('fonts/Montserrat-Regular.ttf') format('truetype');
      }
      /* How-to dialog (rendered from text/how_to_use.md) */
      .how-to-use {
        font-family: 'Montserrat', sans-serif;
        font-weight: 400;
        line-height: 1.6;
      }
      .how-to-use strong {
        font-weight: 700;
      }
      .how-to-use code {
        font-family: 'Geist Mono', monospace;
        font-size: 0.9em;
        color: #c92a2a;
        background-color: #f1f3f5;
        padding: 0.1em 0.35em;
        border-radius: 4px;
      }
      /* Section headers */
      .card-header {
        font-family: 'Montserrat', sans-serif;
        font-weight: 700;
        font-size: 1.2rem;
      }
      /* Dropdown titles */
      .control-label {
        font-family: 'Montserrat', sans-serif;
        font-weight: 600;
      }
      /* Dropdown values */
      .selectize-input,
      .selectize-dropdown {
        font-family: 'Geist Mono', monospace;
      }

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

      /* Allow dropdowns in section 1 to overflow without expanding the card */
      #section_selection,
      #section_selection .card-body,
      #section_selection .bslib-grid {
        overflow: visible !important;
      }
      .selectize-dropdown {
        z-index: 99999 !important;
      }

      /* Mini Map Styling */
      .minimap-container {
        position: relative;
        border-radius: 8px;
        overflow: hidden;
        border: 1px solid #ced4da;
      }
      .minimap-container .leaflet-container {
        background-color: #dee2e6 !important;
      }
      .minimap-center-crosshair {
        position: absolute;
        top: 50%;
        left: 50%;
        transform: translate(-50%, -50%);
        width: 14px;
        height: 14px;
        pointer-events: none;
        z-index: 800;
      }
      .minimap-center-crosshair::before,
      .minimap-center-crosshair::after {
        content: '';
        position: absolute;
        background-color: #0d6efd;
      }
      .minimap-center-crosshair::before {
        top: 6px;
        left: 0;
        width: 14px;
        height: 2px;
      }
      .minimap-center-crosshair::after {
        top: 0;
        left: 6px;
        width: 2px;
        height: 14px;
      }
    "
    ))
  ),

  # Title Header
  div(
    style = "text-align: left; margin-top: 15px; margin-bottom: 20px; color: #2c3e50;",
    div(
      "WOODWELL RISK's",
      style = "font-family: 'Geist Mono', monospace; font-weight: 700; font-size: 1.25rem; line-height: 1.3;"
    ),
    div(
      tagList(
        "Downscaled Climate Model",
        tags$br(),
        "Data Evaluation Dashboard"
      ),
      style = "font-family: 'Montserrat', sans-serif; font-weight: 800; font-size: 2.3rem; line-height: 1.15;"
    )
  ),

  # How-to button under the title (opens a centered dialog with text/how_to_use.txt)
  div(
    style = "margin-top: -8px; margin-bottom: 20px;",
    actionButton(
      "how_to_use",
      "How to use this site",
      class = "btn-outline-secondary btn-sm",
      style = "font-family: 'Montserrat', sans-serif; font-weight: 500; font-size: 0.72rem; padding: 2px 8px; color: #343a40; border-color: #343a40;"
    )
  ),

  # Section 1: Selection Bar & Interactive Mini Map
  card(
    id = "section_selection",
    card_header("1. Selection & Parameters"),
    card_body(
      style = "overflow: visible !important; padding: 18px;",
      # Left 4/5 of the section (two halves) plus the Load button in the last 1/5
      div(
        style = "display: flex; align-items: stretch;",
        div(
          style = "width: 80%; display: flex; gap: 40px; align-items: flex-start;",
          # Left half: dropdown fields (name left, list right), aligned with the map
          div(
            style = "flex: 1; min-width: 0;",
            div(style = "height: 34px;"),
            field_row(
              "Climate Variable",
              selectizeInput(
                "variable",
                NULL,
                choices = setNames(
                  names(VARS_CONFIG),
                  purrr::map_chr(VARS_CONFIG, "label")
                ),
                selected = "tas",
                width = "100%",
                options = list(dropdownParent = "body")
              )
            ),
            field_row(
              "Climate Model",
              selectizeInput(
                "model",
                NULL,
                choices = names(MODELS_CONFIG),
                selected = "MPI-ESM1-2-HR",
                width = "100%",
                options = list(dropdownParent = "body")
              )
            ),
            field_row(
              "Central Year",
              selectizeInput(
                "central_year",
                NULL,
                choices = central_year_choices,
                selected = default_central_year,
                width = "100%",
                options = list(dropdownParent = "body")
              )
            ),
          ),
          # Right half: spatial footprint map and Footprint Center readout
          div(
            style = "flex: 1; min-width: 0;",
            div(
              style = "height: 28px; margin-bottom: 6px; display: flex; align-items: center;",
              span(
                style = "font-family: 'Montserrat', sans-serif; font-weight: 600; font-size: 0.9rem; color: #495057;",
                "Spatial Footprint"
              )
            ),
            div(
              class = "minimap-container",
              div(class = "minimap-center-crosshair"),
              leafletOutput("minimap", height = "225px")
            ),
            div(
              style = "margin-top: 15px;",
              field_row(
                "Footprint Center",
                div(
                  style = "background: #f8f9fa; border: 1px solid #ced4da; border-radius: 6px; padding: 7px 12px; height: 38px; display: flex; align-items: center; justify-content: space-between;",
                  strong(
                    textOutput("selected_coords_text", inline = TRUE),
                    style = "color: #2c3e50; font-family: 'Geist Mono', monospace; font-size: 0.95rem;"
                  ),
                  span(
                    class = "badge bg-secondary",
                    style = "font-size: 0.72rem; font-weight: 500;",
                    "12\u00b0 \u00d7 12\u00b0"
                  )
                )
              )
            )
          )
        ),
        # Last 1/5 of the section: square Load data button, top aligned with the map
        div(
          style = "width: 20%; display: flex; align-items: center; justify-content: center;",
          actionButton(
            "load_data",
            label = tagList(
              "Load",
              tags$br(),
              "data",
              tags$br(),
              icon(
                "cloud-arrow-down",
                style = "font-size: 1.4rem; margin-top: 6px;"
              )
            ),
            class = "btn-primary",
            style = "display: inline-flex; flex-direction: column; align-items: center; justify-content: center; box-sizing: border-box; width: 7.8rem; height: 6rem; padding: 8px; font-size: 1.1rem; font-weight: 700; line-height: 1.2; white-space: normal;"
          )
        )
      )
    )
  ),

  # Section 2: Mean Bias Maps & Directional Controls
  card(
    card_header(
      "2. Climatological Mean Bias (21-Year Average)"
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
          style = "height: 100%; display: flex; align-items: center;",
          div(
            style = "display: flex; flex-direction: column; align-items: center; justify-content: center; padding: 15px 10px; background-color: #f8f9fa; border-radius: 8px; border: 1px solid #e9ecef;",
            h5(
              "Nudge Location",
              style = "font-family: 'Montserrat', sans-serif; font-weight: 600; margin-bottom: 12px; color: #495057;"
            ),
            p(
              HTML(
                "<span style='font-size: 0.9em;'>&#9654;</span> = 1 cell<br><span style='font-size: 1.5em;'>&#9654;</span> = 5 cells"
              ),
              style = "font-family: 'Geist Mono', monospace; font-size: 0.8em; line-height: 0.95; color: #6c757d; text-align: center; margin-bottom: 15px;"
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
    )
  ),

  # Section 3: Mean Annual Cycle
  card(
    card_header(
      "3. Mean Annual Cycle (Selected Location)"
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
      "4. Statistical Distributions (Selected Location)"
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
  # "How to use" dialog: the Markdown text is read from text/how_to_use.md each time
  # it opens, so edits to that file show up without restarting the app
  observeEvent(input$how_to_use, {
    how_to_use_text <- readLines("text/how_to_use.md", warn = FALSE) |>
      paste(collapse = "\n")
    showModal(modalDialog(
      title = "How to use this site",
      div(class = "how-to-use", markdown(how_to_use_text)),
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Close")
    ))
  })

  # Reactive State
  rv <- reactiveValues(
    vectors = NULL,
    footprint = NULL,
    selected_lon = 8.2,
    selected_lat = 46.0,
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
        message = "Loading vector layers...",
        value = 0.5,
        {
          rv$vectors <- load_vectors()
        }
      )
    }
  })

  # Render Interactive Mini Map (admin boundaries only, light grey background)
  output$minimap <- renderLeaflet({
    req(rv$vectors$admin)

    # Isolate initial coordinates so minimap does NOT re-render on pan/drag
    init_lon <- isolate(rv$selected_lon)
    init_lat <- isolate(rv$selected_lat)

    leaflet(
      options = leafletOptions(
        minZoom = 1,
        maxZoom = 9,
        zoomControl = TRUE,
        attributionControl = FALSE,
        # Plate Carrée / Equirectangular CRS: unlike the default Web
        # Mercator, this maps 1 degree latitude and 1 degree longitude to
        # the same screen distance at every latitude, so the fixed-degree
        # footprint box below renders as a constant square regardless of
        # how far north/south it is, instead of growing taller near the
        # poles. worldCopyJump is a Web Mercator-specific feature, so it's
        # dropped here in favor of hard bounds that also keep panning
        # within +/-90 latitude (no wraparound over the poles).
        crs = leafletCRS(crsClass = "L.CRS.EPSG4326"),
        maxBounds = list(list(-90, -180), list(90, 180)),
        maxBoundsViscosity = 1
      )
    ) |>
      addPolygons(
        data = rv$vectors$admin,
        fillColor = "#ffffff",
        fillOpacity = 1,
        weight = 0.75,
        color = "#495057",
        smoothFactor = 1.0,
        options = pathOptions(interactive = FALSE)
      ) |>
      addRectangles(
        lng1 = init_lon - 6,
        lat1 = init_lat - 6,
        lng2 = init_lon + 6,
        lat2 = init_lat + 6,
        layerId = "footprint_rect",
        group = "footprint_group",
        fillColor = "#0d6efd",
        fillOpacity = 0.15,
        color = "#0d6efd",
        weight = 2,
        dashArray = "4, 4",
        options = pathOptions(interactive = FALSE)
      ) |>
      setView(lng = init_lon, lat = init_lat, zoom = 3) |>
      htmlwidgets::onRender(
        "
        function(el, x) {
          var map = this;
          map.on('move zoom', function() {
            var layer = map.layerManager.getLayer('shape', 'footprint_rect');
            if (layer) {
              var c = map.getCenter();
              layer.setBounds([
                [c.lat - 6, c.lng - 6],
                [c.lat + 6, c.lng + 6]
              ]);
            }
          });
        }
      "
      )
  })

  # Drag Mini Map: updates selected coordinates to new viewport center
  observeEvent(input$minimap_center, {
    req(input$minimap_center)
    raw_lon <- input$minimap_center$lng
    raw_lat <- input$minimap_center$lat

    norm_lon <- ((raw_lon + 180) %% 360) - 180
    clamped_lat <- max(min(raw_lat, 85), -85)

    snapped_lon <- round(norm_lon, 1)
    snapped_lat <- round(clamped_lat, 1)

    rv$selected_lon <- snapped_lon
    rv$selected_lat <- snapped_lat
  })

  # Click Mini Map: centers map at clicked coordinate
  observeEvent(input$minimap_click, {
    req(input$minimap_click)
    raw_lon <- input$minimap_click$lng
    raw_lat <- input$minimap_click$lat

    norm_lon <- ((raw_lon + 180) %% 360) - 180
    clamped_lat <- max(min(raw_lat, 85), -85)

    snapped_lon <- round(norm_lon, 1)
    snapped_lat <- round(clamped_lat, 1)

    cur_zoom <- if (!is.null(input$minimap_zoom)) input$minimap_zoom else 3

    leafletProxy("minimap") |>
      setView(lng = snapped_lon, lat = snapped_lat, zoom = cur_zoom)
  })

  # Readout for current selection / nudged coordinate
  output$selected_coords_text <- renderText({
    lon <- if (!is.null(rv$footprint)) rv$curr_lon else rv$selected_lon
    lat <- if (!is.null(rv$footprint)) rv$curr_lat else rv$selected_lat
    lon_str <- if (lon >= 0) {
      paste0(lon, "\u00b0E")
    } else {
      paste0(abs(lon), "\u00b0W")
    }
    lat_str <- if (lat >= 0) {
      paste0(lat, "\u00b0N")
    } else {
      paste0(abs(lat), "\u00b0S")
    }
    paste0(lon_str, ", ", lat_str)
  })

  # Update marker on minimap when location is nudged inside the loaded footprint
  observe({
    req(rv$footprint, rv$curr_lon, rv$curr_lat)
    leafletProxy("minimap") |>
      clearGroup("nudge_marker") |>
      addCircleMarkers(
        lng = rv$curr_lon,
        lat = rv$curr_lat,
        group = "nudge_marker",
        radius = 5,
        color = "#dc3545",
        fillColor = "#ffffff",
        fillOpacity = 1,
        weight = 2,
        options = pathOptions(interactive = FALSE)
      )
  })

  # Load Climate Footprint when clicking "Load data"
  observeEvent(input$load_data, {
    req(
      input$variable,
      input$model,
      rv$selected_lon,
      rv$selected_lat,
      input$central_year
    )

    # Snap coordinates to 0.1 degree
    lon_c <- round(rv$selected_lon, 1)
    lat_c <- round(rv$selected_lat, 1)
    year_c <- as.integer(input$central_year)

    withProgress(
      message = "Loading climate data...",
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

        # incProgress(0.5, detail = "Extracting location time series...")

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
      rv$pt_data <- extract_point_data(rv$footprint, rv$curr_lon, new_lat)
    }
  })

  observeEvent(input$btn_south, {
    req(rv$footprint)
    if (rv$offset_y > -FOOTPRINT_CELLS) {
      rv$offset_y <- rv$offset_y - 1L
      new_lat <- round(rv$footprint$center_lat + rv$offset_y * GRID_RES, 1)
      rv$curr_lat <- new_lat
      rv$pt_data <- extract_point_data(rv$footprint, rv$curr_lon, new_lat)
    }
  })

  observeEvent(input$btn_west, {
    req(rv$footprint)
    if (rv$offset_x > -FOOTPRINT_CELLS) {
      rv$offset_x <- rv$offset_x - 1L
      new_lon <- round(rv$footprint$center_lon + rv$offset_x * GRID_RES, 1)
      rv$curr_lon <- new_lon
      rv$pt_data <- extract_point_data(rv$footprint, new_lon, rv$curr_lat)
    }
  })

  observeEvent(input$btn_east, {
    req(rv$footprint)
    if (rv$offset_x < FOOTPRINT_CELLS) {
      rv$offset_x <- rv$offset_x + 1L
      new_lon <- round(rv$footprint$center_lon + rv$offset_x * GRID_RES, 1)
      rv$curr_lon <- new_lon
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
      rv$pt_data <- extract_point_data(rv$footprint, rv$curr_lon, new_lat)
    }
  })

  observeEvent(input$btn_south_5, {
    req(rv$footprint)
    if (rv$offset_y > -FOOTPRINT_CELLS) {
      rv$offset_y <- max(rv$offset_y - 5L, -as.integer(FOOTPRINT_CELLS))
      new_lat <- round(rv$footprint$center_lat + rv$offset_y * GRID_RES, 1)
      rv$curr_lat <- new_lat
      rv$pt_data <- extract_point_data(rv$footprint, rv$curr_lon, new_lat)
    }
  })

  observeEvent(input$btn_west_5, {
    req(rv$footprint)
    if (rv$offset_x > -FOOTPRINT_CELLS) {
      rv$offset_x <- max(rv$offset_x - 5L, -as.integer(FOOTPRINT_CELLS))
      new_lon <- round(rv$footprint$center_lon + rv$offset_x * GRID_RES, 1)
      rv$curr_lon <- new_lon
      rv$pt_data <- extract_point_data(rv$footprint, new_lon, rv$curr_lat)
    }
  })

  observeEvent(input$btn_east_5, {
    req(rv$footprint)
    if (rv$offset_x < FOOTPRINT_CELLS) {
      rv$offset_x <- min(rv$offset_x + 5L, as.integer(FOOTPRINT_CELLS))
      new_lon <- round(rv$footprint$center_lon + rv$offset_x * GRID_RES, 1)
      rv$curr_lon <- new_lon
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
        vectors = rv$vectors,
        other_label = "ERA5-Land"
      )
    },
    res = 110
    # Render at 2x pixels (res 192) and let the browser scale down; the figure
    # keeps the same physical size as at res 96 with the CSS width/height.
    # width = function() {
    #   1.1 * (session$clientData$output_map_era5_width %||% 480)
    # },
    # height = 1.1 * 580,
    # res = 96 * 1.1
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
        vectors = rv$vectors,
        other_label = "GCM"
      )
    },
    res = 110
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
    res = 110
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
    res = 110
  )
}

shinyApp(ui, server)
