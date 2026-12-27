# =============================================================================
# PUBLIC HURRICANE ISAIAS DASHBOARD
#
# Uses ONLY sanitized/post-binned Facebook population data in public_data/.
# DO NOT deploy R/data.R, raw Parquet files, or prepare_public_data.R.
#
# HURRICANE TRACKING SETUP
# The dashboard requires R/3_hurricane_functions.R to display the observed
# hurricane path and forecast track on the County and Bing Tile maps.
#
# If the hurricane path disappears after updating the dashboard, run the
# following commands in RStudio from the Hurricane Isaias project directory:
#
# dir.create("isaias_deploy/R", recursive = TRUE, showWarnings = FALSE)
#
# file.copy(
#   from = "../../EDA_Code/3_hurricane_functions.R",
#   to = "isaias_deploy/R/3_hurricane_functions.R",
#   overwrite = TRUE
# )
#
# Verify that the file exists:
#
# file.exists("isaias_deploy/R/3_hurricane_functions.R")
#
# Then restart the dashboard:
#
# shiny::runApp("isaias_deploy")
#
# IMPORTANT:
# - The hurricane functions use separate storm-tracking data.
# - Keep R/3_hurricane_functions.R in the deployed application.
# - Hurricane tracking must not require access to raw Meta population data.
# - Retain approved hurricane-track cache files if needed.
# =============================================================================
library(shiny)
library(dplyr)
library(lubridate)
library(sf)
library(leaflet)
library(plotly)
library(scales)
library(htmltools)
library(DT)
source('R/public_data.R')
APP_DATA <- load_public_data()
TZ <- 'America/Chicago'
county_df <- APP_DATA$county_df
bing_df <- APP_DATA$scatter_df
counties_sf <- APP_DATA$counties
county_dates <- sort(unique(county_df$date))
bing_dates <- sort(unique(bing_df$date))
STORM_NAME <- 'Isaias'
STORM_ID <- 'AL092026'
MAP_LNG <- -98.5
MAP_LAT <- 39
MAP_ZOOM <- 4
BING_LNG <- -87
BING_LAT <- 31
BING_ZOOM <- 7
COUNTY_CAP <- 100
BING_CAP <- 300
bing_difference_cap <- 1000
# The numeric inputs here are approved bucket representatives, never raw counts.
county_difference_cap <- max(1000, max(abs(county_df$n_difference),na.rm=TRUE))
make_palette <- function(cap) {
  leaflet::colorNumeric(palette=c('#8B0000','#CD5C5C','#FFFFFF','#66A875','#006400'),
                        domain=c(-cap,cap), na.color='transparent')
}
county_palette <- make_palette(COUNTY_CAP)
bing_palette <- make_palette(BING_CAP)
bing_difference_palette <- make_palette(bing_difference_cap)
county_difference_palette <- make_palette(county_difference_cap)
# Continuous purple legend; only sanitized minimum-of-bin counts are passed in.
total_palette <- leaflet::colorNumeric(
  palette = grDevices::colorRampPalette(
    c('#FFFFFF', '#B278DE', '#7424AD', '#480B80', '#18002E')
  )(256),
  domain = c(APP_DATA$legend$total_min, APP_DATA$legend$total_max),
  na.color = 'transparent'
)
cap_values <- function(x,cap) pmax(-cap,pmin(cap,x))
format_percent <- function(x) ifelse(is.na(x),'N/A',paste0(round(x,1),'%'))
time_choices <- function(times) {
  times <- sort(unique(times))
  setNames(as.character(as.numeric(times)),format(times,'%I:%M %p',tz=TZ))
}
# Approved numeric count values are bin midpoints used for plotting only.
county_rounded_value <- function(x) x

# =============================================================================
# 3. DEFAULT COUNTIES
# =============================================================================

# Baldwin, AL      — Gulf Shores
# Bay, FL          — Panama City Beach
# Escambia, FL     — Pensacola
# Okaloosa, FL     — Destin
# Tuscaloosa, AL   — Tuscaloosa
# Walton, FL       — Walton County

default_counties <- c(
  "01003",
  "12005",
  "12033",
  "12091",
  "01125",
  "12131"
)

default_counties <- intersect(
  default_counties,
  county_df$county_geoid
)

# =============================================================================
# 4. CITY ANNOTATIONS
# =============================================================================

# Exact city locations and label offsets from 0_event_config.R.

cities <- data.frame(
  place = c(
    "Gulf Shores",
    "Pensacola",
    "Destin",
    "Panama City Beach",
    "Tuscaloosa"
  ),
  lon = c(
    -87.7008,
    -87.2194,
    -86.4571,
    -85.8889,
    -87.5692
  ),
  lat = c(
    30.2460,
    30.4073,
    30.3891,
    30.2303,
    33.2098
  ),
  label_dx_m = c(
    -25000,
    -25000,
    15000,
    0,
    18000
  ),
  label_dy_m = c(
    22000,
    22000,
    22000,
    -18000,
    -18000
  ),
  stringsAsFactors = FALSE
)

# =============================================================================
# 5. ADD YELLOW CITY POINTERS TO LEAFLET
# =============================================================================

# =============================================================================
# 5B. CITY LABELS AND DIRECTIONAL ARROWS
# =============================================================================

add_city_arrows <- function(map, cities) {
  
  if (is.null(cities) || nrow(cities) == 0) {
    return(map)
  }
  
  # Convert city coordinates to meters so the arrows
  # and arrowheads use the same geographic projection.
  
  city_sf <- sf::st_as_sf(
    cities,
    coords = c("lon", "lat"),
    crs = 4326,
    remove = FALSE
  ) |>
    sf::st_transform(3857)
  
  xy <- sf::st_coordinates(city_sf)
  
  label_xy <- cbind(
    xy[, 1] + cities$label_dx_m,
    xy[, 2] + cities$label_dy_m
  )
  
  # Convert projected coordinates back to longitude/latitude.
  
  to_lonlat <- function(coords) {
    
    pts <- sf::st_sfc(
      lapply(seq_len(nrow(coords)), function(i) {
        sf::st_point(as.numeric(coords[i, ]))
      }),
      crs = 3857
    )
    
    sf::st_coordinates(
      sf::st_transform(pts, 4326)
    )
  }
  
  labels <- to_lonlat(label_xy)
  
  # ---------------------------------------------------------------------------
  # Draw directional arrows
  # ---------------------------------------------------------------------------
  
  for (i in seq_len(nrow(cities))) {
    
    start <- label_xy[i, ]
    end <- xy[i, ]
    
    # Direction from label to city.
    direction <- end - start
    distance <- sqrt(sum(direction^2))
    
    if (distance == 0) next
    
    unit_direction <- direction / distance
    
    # Perpendicular vector used for arrowhead width.
    perpendicular <- c(
      -unit_direction[2],
      unit_direction[1]
    )
    
    # Arrowhead dimensions in projected meters.
    head_length <- min(6500, distance * 0.35)
    head_width <- head_length * 0.55
    
    # Arrowhead base.
    base <- end - head_length * unit_direction
    
    # Triangle: city at tip.
    head_xy <- rbind(
      end,
      base + head_width / 2 * perpendicular,
      base - head_width / 2 * perpendicular,
      end
    )
    
    # Convert shaft and head to geographic coordinates.
    shaft_coords <- to_lonlat(rbind(start, end))
    
    head_coords <- to_lonlat(head_xy)
    
    # Black outline beneath the yellow shaft.
    map <- map |>
      addPolylines(
        lng = shaft_coords[, 1],
        lat = shaft_coords[, 2],
        color = "#000000",
        weight = 6,
        opacity = 1,
        group = "city_arrows"
      )
    
    # Yellow interior.
    map <- map |>
      addPolylines(
        lng = shaft_coords[, 1],
        lat = shaft_coords[, 2],
        color = "#F2E85C",
        weight = 3,
        opacity = 1,
        group = "city_arrows"
      )
    
    # Yellow triangular arrowhead with black border.
    map <- map |>
      addPolygons(
        lng = head_coords[, 1],
        lat = head_coords[, 2],
        fillColor = "#F2E85C",
        fillOpacity = 1,
        color = "#000000",
        weight = 2,
        opacity = 1,
        group = "city_arrows"
      )
  }
  
  # ---------------------------------------------------------------------------
  # White labels with black outlines
  # ---------------------------------------------------------------------------
  
  map <- map |>
    addLabelOnlyMarkers(
      lng = labels[, 1],
      lat = labels[, 2],
      label = as.character(cities$place),
      labelOptions = labelOptions(
        noHide = TRUE,
        direction = "center",
        textOnly = FALSE,
        style = list(
          "font-weight" = "bold",
          "color" = "#000000",
          "background-color" = "#FFFFFF",
          "border" = "1px solid #000000",
          "border-radius" = "3px",
          "padding" = "4px 4px"
        )
      ),
      group = "city_arrows"
    )
  
  map
}

# =============================================================================
# 6. LOAD HURRICANE TRACKING FUNCTIONS
# =============================================================================

hurricane_file_candidates <- c(
  file.path("..", "..", "EDA_Code", "3_hurricane_functions.R"),
  file.path(
    "..", "..",
    "Situation_Reports",
    "2026_10_Florida_Gulf_Hurricane",
    "EDA_Code",
    "3_hurricane_functions.R"
  ),
  file.path(
    "..", "..",
    "Situation_Reports",
    "2026_10_Florida_Gulf_Hurricane",
    "3_hurricane_functions.R"
  ),
  file.path("R", "3_hurricane_functions.R")
)

existing_hurricane_files <- hurricane_file_candidates[
  file.exists(hurricane_file_candidates)
]

hurricane_script_available <- length(existing_hurricane_files) > 0

if (hurricane_script_available) {
  source(existing_hurricane_files[1], local = TRUE)
} else {
  warning(
    "3_hurricane_functions.R not found. ",
    "Population maps will remain available."
  )
}

# =============================================================================
# 7. CACHE HURRICANE DATA
# =============================================================================

TRACK_CACHE_DIR <- file.path("cache", "hurricane")

dir.create(
  TRACK_CACHE_DIR,
  recursive = TRUE,
  showWarnings = FALSE
)

read_cached_track <- function(name, load_fn) {
  
  cache_path <- file.path(
    TRACK_CACHE_DIR,
    paste0(name, ".rds")
  )
  
  if (file.exists(cache_path)) {
    cached <- tryCatch(readRDS(cache_path), error = function(e) NULL)
    
    if (!is.null(cached)) return(cached)
  }
  
  fetched <- tryCatch(
    load_fn(),
    error = function(e) {
      warning(
        "Hurricane tracking data unavailable: ",
        conditionMessage(e)
      )
      NULL
    }
  )
  
  if (!is.null(fetched) && nrow(fetched) > 0) {
    saveRDS(fetched, cache_path)
  }
  
  fetched
}

observed_track <- NULL
forecast_deck <- NULL

if (hurricane_script_available) {
  
  observed_track <- read_cached_track(
    paste0(tolower(STORM_ID), "_best_track"),
    function() get_storm_track(STORM_ID)
  )
  
  forecast_deck <- read_cached_track(
    paste0(tolower(STORM_ID), "_forecast_deck"),
    
    function() {
      
      id <- tolower(STORM_ID)
      yr <- substr(id, 5, 8)
      
      urls <- c(
        paste0(ATCF_AIDS, "a", id, ".dat.gz"),
        paste0(ATCF_AIDS, "a", id, ".dat"),
        paste0(ATCF_ARCH, yr, "/a", id, ".dat.gz"),
        paste0(ATCF_ARCH, yr, "/a", id, ".dat")
      )
      
      for (u in urls) {
        d <- parse_atcf(safe_lines(u))
        
        if (!is.null(d) && nrow(d) > 0) {
          
          d <- d[
            d$tech == "OFCL" &
              is.finite(d$lat) &
              is.finite(d$lon) &
              !is.na(d$time) &
              !is.na(d$tau),
            ,
            drop = FALSE
          ]
          
          if (nrow(d) > 0) return(d)
        }
      }
      
      NULL
    }
  )
}

# =============================================================================
# 8. FILTER HURRICANE TRACK BY SELECTED TIME
# =============================================================================

track_at_time <- function(selected_epoch) {
  
  cutoff <- as.POSIXct(
    selected_epoch,
    origin = "1970-01-01",
    tz = "UTC"
  )
  
  observed <- NULL
  current <- NULL
  forecast <- NULL
  
  if (!is.null(observed_track) && nrow(observed_track) > 0) {
    
    observed <- observed_track[
      !is.na(observed_track$time) &
        observed_track$time <= cutoff,
      ,
      drop = FALSE
    ]
    
    observed <- observed[order(observed$time), , drop = FALSE]
    
    if (nrow(observed) > 0) {
      current <- utils::tail(observed, 1)
    }
  }
  
  if (!is.null(forecast_deck) && nrow(forecast_deck) > 0) {
    
    eligible <- forecast_deck[
      !is.na(forecast_deck$time) &
        forecast_deck$time <= cutoff,
      ,
      drop = FALSE
    ]
    
    if (nrow(eligible) > 0) {
      
      latest_issue <- max(eligible$time)
      
      forecast <- eligible[
        eligible$time == latest_issue,
        ,
        drop = FALSE
      ]
      
      forecast <- forecast[
        order(forecast$tau, -forecast$wind_kt),
        ,
        drop = FALSE
      ]
      
      forecast <- forecast[
        !duplicated(forecast$tau),
        ,
        drop = FALSE
      ]
      
      forecast$valid_time <- forecast$time + forecast$tau * 3600
      forecast$category <- saffir_simpson(forecast$wind_kt)
    }
  }
  
  list(
    observed = observed,
    current = current,
    forecast = forecast
  )
}

# =============================================================================
# 9. HURRICANE MARKER POPUPS
# =============================================================================

storm_popup <- function(x, forecast = FALSE) {
  
  dates <- if (forecast) x$valid_time else x$time
  
  paste0(
    "<b>", htmltools::htmlEscape(STORM_NAME), "</b>",
    "<br>",
    if (forecast) "Forecast valid: " else "Observed: ",
    format(dates, "%b %d, %Y %I:%M %p %Z", tz = TZ),
    "<br>Intensity: ", as.character(x$category),
    "<br>Wind: ",
    ifelse(
      is.na(x$wind_kt),
      "N/A",
      paste0(x$wind_kt, " kt")
    )
  )
}

# =============================================================================
# 10. ADD HURRICANE TRACK TO LEAFLET
# =============================================================================

add_hurricane_to_map <- function(map, selected_epoch, show = TRUE) {
  
  if (!isTRUE(show) || !hurricane_script_available) {
    return(map)
  }
  
  d <- track_at_time(selected_epoch)
  
  obs <- d$observed
  fc <- d$forecast
  
  # Observed track line.
  if (!is.null(obs) && nrow(obs) >= 2) {
    map <- map |>
      addPolylines(
        lng = obs$lon,
        lat = obs$lat,
        color = "#242424",
        weight = 3.5,
        opacity = 0.95,
        group = "hurricane"
      )
  }
  
  # Observed markers and latest storm center.
  if (!is.null(obs) && nrow(obs) > 0) {
    
    colors <- unname(SS_COLORS[as.character(obs$category)])
    colors[is.na(colors)] <- "#FFFFFF"
    
    map <- map |>
      addCircleMarkers(
        lng = obs$lon,
        lat = obs$lat,
        radius = 5,
        fillColor = colors,
        fillOpacity = 1,
        stroke = TRUE,
        color = "#242424",
        weight = 1.1,
        popup = storm_popup(obs),
        group = "hurricane"
      )
    
    last <- d$current
    
    map <- map |>
      addCircleMarkers(
        lng = last$lon,
        lat = last$lat,
        radius = 9,
        fillColor = "#FFFFFF",
        fillOpacity = 1,
        color = "#000000",
        weight = 3,
        popup = paste0(
          "<b>Latest observed center</b><br>",
          storm_popup(last)
        ),
        group = "hurricane"
      )
  }
  
  # Official forecast track.
  if (!is.null(fc) && nrow(fc) > 0) {
    
    line_lon <- fc$lon
    line_lat <- fc$lat
    
    if (!is.null(d$current) && nrow(d$current) > 0) {
      line_lon <- c(d$current$lon, line_lon)
      line_lat <- c(d$current$lat, line_lat)
    }
    
    if (length(line_lon) >= 2) {
      map <- map |>
        addPolylines(
          lng = line_lon,
          lat = line_lat,
          color = "#D32F2F",
          weight = 3,
          dashArray = "8,7",
          opacity = 0.95,
          group = "hurricane"
        )
    }
    
    colors <- unname(SS_COLORS[as.character(fc$category)])
    colors[is.na(colors)] <- "#FFFFFF"
    
    map <- map |>
      addCircleMarkers(
        lng = fc$lon,
        lat = fc$lat,
        radius = 6,
        fillColor = colors,
        fillOpacity = 1,
        stroke = TRUE,
        color = "#D32F2F",
        weight = 2,
        popup = storm_popup(fc, forecast = TRUE),
        group = "hurricane"
      )
  }
  
  map
}

# =============================================================================
# 11. STORM TRACKING NOTE
# =============================================================================

storm_tracking_note <- function() {
  
  tagList(
    p(
      tags$b("Storm tracking note: "),
      "The National Hurricane Center issued its final ",
      "Isaias advisory on October 10, 2026 at 4:00 AM CDT. ",
      "The Weather Prediction Center continued public ",
      "advisories through October 11, 2026 at 10:00 AM CDT. ",
      "The population dataset continues beyond those advisories."
    ),
    
    tags$small(
      tags$a(
        "NOAA/NHC advisory archive",
        href = "https://www.nhc.noaa.gov/archive/2026/ISAIAS.shtml",
        target = "_blank"
      ),
      " | ",
      tags$a(
        "WPC tropical advisories",
        href = paste0(
          "https://www.wpc.ncep.noaa.gov/tropical/",
          "tropical_advisories.php?storm=ISAIAS"
        ),
        target = "_blank"
      )
    )
  )
}

# =============================================================================
# 12. USER INTERFACE
# =============================================================================

ui <- fluidPage(
  
  tags$head(
    tags$style(HTML("

      body {
        font-family: Arial, Helvetica, sans-serif;
        background: #FFFFFF;
      }

      h1, h2, h3, h4 {
        color: #003366;
      }

      .nav-tabs > li > a {
        color: #003366;
        font-weight: 600;
      }

      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:hover {
        background: #003366;
        color: #FFFFFF;
      }

      .control-panel {
        background: #f7f9fb;
        border: 1px solid #d9e1e8;
        border-radius: 8px;
        padding: 16px;
        margin-bottom: 16px;
      }

      .info-box {
        background: #f7f9fb;
        border-left: 5px solid #003366;
        padding: 15px 18px;
        margin-bottom: 18px;
      }

    "))
  ),
  
  titlePanel(
    "Hurricane Isaias — Population Change Dashboard"
  ),
  
  # ---------------------------------------------------------------------------
  # Hurricane background and explanation
  # ---------------------------------------------------------------------------
  
  div(
    class = "info-box",
    
    p(
      "Hurricane Isaias developed over the Gulf of Mexico ",
      "in early October 2026, with the National Hurricane ",
      "Center issuing its first advisory on October 6. ",
      "As the storm approached the northern Gulf Coast, ",
      "officials issued hurricane and storm-surge alerts ",
      "for coastal communities. Isaias made landfall near ",
      "Destin, Florida, at approximately 8:30 PM CDT on ",
      "October 9 as a Category 2 hurricane, with maximum ",
      "sustained winds of about 105 mph. The Florida ",
      "Panhandle and southeastern Alabama experienced ",
      "damaging winds, fallen trees, structural damage, ",
      "and power outages. Storm surge also caused ",
      "significant beach erosion, coastal-road overwash, ",
      "and damage to shoreline infrastructure. Rainfall ",
      "totals of 4 to more than 8 inches contributed ",
      "to flash flooding, while local storm reports ",
      "documented hurricane-force gusts in Bay and ",
      "Walton counties. The storm weakened after ",
      "moving inland, but its hazards continued ",
      "into October 10 and beyond. In collaboration with ",
      "Meta AI for Good, NSF AI-SDM worked to examin changes in ",
      "estimated Facebook-user populations."
    ),
    
    p(
      tags$small(
        "Sources: ",
        tags$a(
          "NHC landfall update",
          href = paste0(
            "https://www.nhc.noaa.gov/archive/2026/",
            "al09/al092026.update.10100129.shtml"
          ),
          target = "_blank"
        ),
        " | ",
        tags$a(
          "NWS Tallahassee climate summary",
          href = paste0(
            "https://www.weather.gov/media/tae/",
            "TAE_MonthlyClimateSum_Oct2026.pdf"
          ),
          target = "_blank"
        )
      )
    ),
    
    p(
      tags$b(
      "Facebook-user population data are reported only for users ",
      "who have opted into location services and are located within ",
      "the designated affected region."
      )
    ),
    
    p(
      tags$b(
        "Estimated Facebook-user population change relative ",
        "to baseline. Dark red indicates population below ",
        "baseline; dark green indicates population above ",
        "baseline. Unreported areas are left uncolored."
      )
    ),
    
    p(
      tags$b(
        "The hurricane overlay advances with the selected ",
        "map time. Solid dark line = observed track; ",
        "dashed red = latest eligible official forecast, ",
        "when available."
      )
    )
  ),
  
  # ---------------------------------------------------------------------------
  # Dashboard tabs
  # ---------------------------------------------------------------------------
  
  tabsetPanel(
    
    id = "main_tabs",
    
    # =========================================================================
    # COUNTY SUMMARY — FIRST TAB
    # =========================================================================
    
    tabPanel(
      "County Summary",
      br(),
      fluidRow(
        column(
          3,
          div(
            class = "control-panel",
            h4("County Summary Controls"),
            dateInput(
              "summary_date", "Date:",
              value = min(county_dates),
              min = min(county_dates),
              max = max(county_dates)
            ),
            selectInput(
              "summary_time", "Time (Central):",
              choices = time_choices(county_df$datetime[
                county_df$date == min(county_dates)
              ])
            ),
            selectInput(
              "summary_direction", "Rank counties by:",
              choices = c(
                "Largest population declines" = "decline",
                "Largest population increases" = "increase"
              ),
              selected = "decline"
            ),
            selectInput(
              "summary_metric", "Measure rankings by:",
              choices = c(
                "Percentage change (%)" = "percent_change",
                "Approximate change in users (binned)" = "n_difference"
              ),
              selected = "percent_change"
            ),
            sliderInput(
              "summary_n", "Counties shown in bar chart:",
              min = 5, max = 30, value = 20, step = 5
            ),
            hr(),
            p("Rank counties by the largest declines or increases, ",
              "using either published percentages or binned user differences."))
        ),
        column(
          9,
          h4(textOutput("county_summary_heading", inline = TRUE)),
          plotlyOutput("county_summary_chart", height = 520)
        )
      ),
      h4("County-level population summary"),
      DTOutput("county_summary_table"),
      br()
    ),
    
    # =========================================================================
    # COUNTY POPULATION MAP
    # =========================================================================
    
    tabPanel(
      "County Population Map",
      br(),
      
      fluidRow(
        column(
          3,
          div(
            class = "control-panel",
            
            h4("County Map Controls"),
            
            dateInput(
              "county_date",
              "Date:",
              value = min(county_dates),
              min = min(county_dates),
              max = max(county_dates)
            ),
            
            selectInput(
              "county_time", "Time (Central):",
              choices = time_choices(county_df$datetime[
                county_df$date == min(county_dates)
              ])
            ),
            
            selectInput(
              "county_metric",
              "Population metric:",
              choices = c(
                "Percentage change from baseline (%)" =
                  "percent_change",
                "Binned difference from baseline (users)" =
                  "n_difference"
              ),
              selected = "percent_change"
            ),
            
            checkboxInput(
              "county_show_hurricane",
              "Show hurricane track",
              value = TRUE
            ),
            
            hr(),
            
            p(
              "Choose percentage change or raw difference ",
              "in Facebook users relative to baseline. ",
              "Roads and rivers are visible in the ",
              "OpenStreetMap basemap."
            ),
            
            storm_tracking_note()
          )
        ),
        
        column(
          9,
          leafletOutput("county_map", height = 650)
        )
      )
    ),
    
    # =========================================================================
    # BING TILE MAP
    # =========================================================================
    
    tabPanel(
      "Bing Tile Population Map",
      br(),
      
      fluidRow(
        column(
          3,
          div(
            class = "control-panel",
            
            h4("Bing Tile Controls"),
            
            dateInput(
              "bing_date",
              "Date:",
              value = min(bing_dates),
              min = min(bing_dates),
              max = max(bing_dates)
            ),
            
            selectInput(
              "bing_time", "Time (Central):",
              choices = time_choices(bing_df$datetime[
                bing_df$date == min(bing_dates)
              ])
            ),
            
            selectInput(
              "bing_metric",
              "Population metric:",
              choices = c(
                "Binned difference from baseline (users)" = "n_difference",
                "Percentage change from baseline (%)" = "percent_change",
                "Opted-in Facebook users" = "n_crisis"
              ),
              selected = "n_difference"
            ),
            
            checkboxInput(
              "bing_show_hurricane",
              "Show hurricane track",
              value = TRUE
            ),
            
            # NEW: Independent city annotation toggle.
            checkboxInput(
              "bing_show_cities",
              "Show city labels",
              value = TRUE
            ),
            
            hr(),
            
            p(
              "Bing rectangles are drawn without borders on a minimal gray ",
              "basemap. User counts and differences are shown in ranges; ",
              "total-user tile colors reflect the minimum of each published bin. ",
              "The hurricane track and city annotations are drawn above ",
              "the population tiles."
            ),
            
            storm_tracking_note()
          )
        ),
        
        column(
          9,
          leafletOutput("bing_map", height = 650)
        )
      )
    ),
    
    # =========================================================================
    # COUNTY TIME SERIES
    # =========================================================================
    
    tabPanel(
      "County Time Series",
      br(),
      
      fluidRow(
        column(
          3,
          div(
            class = "control-panel",
            
            h4("Time Series Controls"),
            
            selectInput(
              "timeseries_metric",
              "Display Metric:",
              choices = c(
                "Percent Change from Baseline" = "percent_change",
                "Binned Facebook Users During Crisis" = "n_crisis",
                "Binned Difference from Baseline" = "n_difference"
              ),
              selected = "percent_change"
            ),
            
            selectizeInput(
              "timeseries_counties",
              "Counties:",
              choices = APP_DATA$available_counties,
              selected = default_counties,
              multiple = TRUE,
              options = list(
                placeholder = "Select counties"
              )
            ),
            
            hr(),
            
            p(
              "Default counties represent ",
              "Gulf Shores (Baldwin, AL), ",
              "Panama City Beach (Bay, FL), ",
              "Pensacola (Escambia, FL), ",
              "Destin (Okaloosa, FL), ",
              "Tuscaloosa (Tuscaloosa, AL), ",
              "with Walton County having the largest exodus."
            )
          )
        ),
        
        column(
          9,
          plotlyOutput("county_timeseries", height = 620)
        )
      )
    )
  )
)

# =============================================================================
# 13. SERVER
# =============================================================================

server <- function(input, output, session) {
  
  # ===========================================================================
  # DATE/TIME DROPDOWNS
  # ===========================================================================
  
  observeEvent(input$summary_date, {
    available <- sort(unique(
      county_df$datetime[
        county_df$date == as.Date(input$summary_date)
      ]
    ))
    choices <- time_choices(available)
    updateSelectInput(
      session, "summary_time", choices = choices,
      selected = if (length(choices)) unname(choices[1]) else character(0)
    )
  })
  
  summary_selected_time <- reactive({
    req(input$summary_time)
    as.numeric(input$summary_time)
  })
  
  # Rankings use public 0.1%-rounded percentages or bucket representative counts.
  # Raw user-count rankings are NOT available in the public app.
  county_summary_data <- reactive({
    selected <- summary_selected_time()
    county_df |>
      filter(
        abs(as.numeric(datetime) - selected) < 1,
        is.finite(percent_change),
        is.finite(n_difference)
      )
  })
  
  summary_ranked_data <- reactive({
    metric <- req(input$summary_metric)
    direction <- req(input$summary_direction)
    req(metric %in% c("percent_change", "n_difference"))
    req(direction %in% c("decline", "increase"))
    
    x <- county_summary_data()
    if (direction == "decline") {
      x |>
        filter(.data[[metric]] < 0) |>
        arrange(.data[[metric]], county_state, county_name)
    } else {
      x |>
        filter(.data[[metric]] > 0) |>
        arrange(desc(.data[[metric]]), county_state, county_name)
    }
  })
  
  output$county_summary_heading <- renderText({
    paste0(
      if (input$summary_direction == "increase") {
        "Largest county population increases"
      } else {
        "Largest county population declines"
      },
      if (input$summary_metric == "n_difference") {
        " — by binned user difference"
      } else {
        " — by percentage change"
      }
    )
  })
  
  output$county_summary_table <- DT::renderDT({
    x <- summary_ranked_data()
    shown <- x |>
      transmute(
        County = county_label,
        `Percent change (%)` = round(percent_change, 1),
        `Users during crisis` = n_crisis_band,
        `Baseline users` = n_baseline_band,
        `Difference from baseline` = n_difference_band
      )
    
    DT::datatable(
      shown,
      rownames = FALSE,
      options = list(
        pageLength = 15,
        lengthMenu = c(10, 15, 25, 50),
        scrollX = TRUE,
        dom = "lfrtip",
        order = list()
      ),
      filter = "top",
      escape = TRUE
    )
  })
  
  output$county_summary_chart <- renderPlotly({
    req(input$summary_n)
    metric <- req(input$summary_metric)
    direction <- req(input$summary_direction)
    x <- summary_ranked_data() |>
      slice_head(n = as.integer(input$summary_n))
    
    if (nrow(x) == 0) {
      return(
        plotly::plot_ly() |>
          plotly::layout(
            annotations = list(list(
              text = paste0(
                "No county population ",
                if (direction == "increase") "increases" else "declines",
                " for this time window."
              ),
              x = 0.5, y = 0.5,
              xref = "paper", yref = "paper",
              showarrow = FALSE
            )),
            xaxis = list(visible = FALSE),
            yaxis = list(visible = FALSE)
          )
      )
    }
    
    x$county_label <- factor(
      x$county_label,
      levels = rev(unique(x$county_label))
    )
    
    hover <- paste0(
      "<b>", htmltools::htmlEscape(as.character(x$county_label)), "</b>",
      "<br>Percent change: ", format_percent(x$percent_change),
      "<br>Users during crisis: ", x$n_crisis_band,
      "<br>Binned difference: ", x$n_difference_band
    )
    
    plotly::plot_ly(
      data = x,
      x = x[[metric]],
      y = ~county_label,
      type = "bar", orientation = "h",
      marker = list(color = if (direction == "increase") "#006400" else "#8B0000"),
      text = hover, hoverinfo = "text",
      textposition = "none"
    ) |>
      plotly::layout(
        xaxis = list(
          title = if (metric == "percent_change") {
            "Change from baseline (%)"
          } else {
            "Change from baseline (users)"
          },
          zeroline = TRUE
        ),
        yaxis = list(title = "", automargin = TRUE),
        margin = list(l = 130, r = 25, t = 15, b = 55)
      )
  })
  
  observeEvent(input$county_date, {
    
    available <- sort(unique(
      county_df$datetime[
        county_df$date == as.Date(input$county_date)
      ]
    ))
    
    choices <- time_choices(available)
    
    updateSelectInput(
      session,
      "county_time",
      choices = choices,
      selected = if (length(choices)) {
        unname(choices[1])
      } else {
        character(0)
      }
    )
  })
  
  observeEvent(input$bing_date, {
    
    available <- sort(unique(
      bing_df$datetime[
        bing_df$date == as.Date(input$bing_date)
      ]
    ))
    
    choices <- time_choices(available)
    
    updateSelectInput(
      session,
      "bing_time",
      choices = choices,
      selected = if (length(choices)) {
        unname(choices[1])
      } else {
        character(0)
      }
    )
  })
  
  county_selected_time <- reactive({
    req(input$county_time)
    as.numeric(input$county_time)
  })
  
  bing_selected_time <- reactive({
    req(input$bing_time)
    as.numeric(input$bing_time)
  })
  
  # ===========================================================================
  # COUNTY MAP DATA
  # ===========================================================================
  
  county_map_data <- reactive({
    
    selected <- county_selected_time()
    metric <- req(input$county_metric)
    
    req(metric %in% c("percent_change", "n_difference"))
    
    values <- county_df |>
      filter(
        abs(as.numeric(datetime) - selected) < 1,
        is.finite(.data[[metric]])
      )
    
    counties_sf |>
      inner_join(
        values,
        by = "county_geoid",
        suffix = c(".geo", "")
      )
  })
  
  # ===========================================================================
  # COUNTY BASE MAP
  # ===========================================================================
  
  # ==========================================================================
  # COUNTY MAP — single render path fixes initial blank-map race.
  # ===========================================================================
  
  output$county_map <- renderLeaflet({
    selected <- county_selected_time()
    metric <- req(input$county_metric)
    x <- county_map_data()
    is_percentage <- identical(metric, "percent_change")
    
    palette <- if (is_percentage) county_palette else county_difference_palette
    cap <- if (is_percentage) COUNTY_CAP else county_difference_cap
    legend_title <- if (is_percentage) {
      "Population Change (%)"
    } else {
      "Difference from Baseline (users)"
    }
    
    map <- leaflet(
      options = leafletOptions(preferCanvas = TRUE)
    ) |>
      addProviderTiles(providers$OpenStreetMap.Mapnik) |>
      setView(lng = BING_LNG, lat = BING_LAT, zoom = BING_ZOOM)
    
    if (nrow(x) > 0) {
      map_values <- if (is_percentage) {
        x$percent_change
      } else {
        county_rounded_value(x$n_difference)
      }
      colors <- palette(cap_values(map_values, cap))
      
      # Show only the approved published counts and percentages in popups.
      popup <- paste0(
        "<b>", htmltools::htmlEscape(x$county_name), ", ",
        htmltools::htmlEscape(x$county_state), "</b>",
        if (is_percentage) {
          paste0("<br>Percent change from baseline: ",
                 format_percent(x$percent_change))
        } else {
          paste0("<br>Difference from baseline (users): ",
                 x$n_difference_band)
        },
        "<br>Total Facebook users: ",
        x$n_crisis_band
      )
      
      map <- map |>
        addPolygons(
          data = x,
          group = "population",
          fillColor = colors,
          fillOpacity = 0.80,
          color = "#666666",
          opacity = 0.9,
          weight = 0.7,
          popup = popup,
          highlightOptions = highlightOptions(
            weight = 2, color = "#222222",
            fillOpacity = 0.95, bringToFront = TRUE
          )
        ) |>
        addLegend(
          pal = palette, values = c(-cap, 0, cap),
          position = "bottomright", title = legend_title,
          labFormat = if (is_percentage) {
            labelFormat(suffix = "%")
          } else {
            labelFormat(big.mark = ",", digits = 0)
          },
          opacity = 1
        )
    }
    
    # Hurricane data are rendered above the county polygons.
    add_hurricane_to_map(
      map, selected, show = isTRUE(input$county_show_hurricane)
    )
  })
  
  # ===========================================================================
  # BING MAP DATA
  # ===========================================================================
  
  # =============================================================================
  # BING MAP DATA
  # =============================================================================
  
  bing_map_data <- reactive({
    
    selected <- bing_selected_time()
    metric <- req(input$bing_metric)
    
    req(metric %in% c(
      "percent_change",
      "n_difference",
      "n_crisis"
    ))
    
    x <- bing_df |>
      filter(
        abs(as.numeric(datetime) - selected) < 1,
        
        is.finite(.data[[metric]]),
        
        is.finite(tile_west),
        is.finite(tile_south),
        is.finite(tile_east),
        is.finite(tile_north),
        
        tile_west < tile_east,
        tile_south < tile_north
      )
    
    message(
      "Bing map: ",
      nrow(x),
      " tiles selected | Metric: ",
      metric
    )
    
    x
  })
  
  # ===========================================================================
  # BING TILE MAP
  # ===========================================================================
  
  output$bing_map <- renderLeaflet({
    
    selected <- bing_selected_time()
    x <- bing_map_data()
    
    # Always render a Leaflet widget, even with no population observations.
    if (nrow(x) == 0) {
      
      map <- leaflet(
        options = leafletOptions(preferCanvas = TRUE)
      ) |>
        addProviderTiles(providers$Esri.WorldGrayCanvas) |>
        setView(
          lng = BING_LNG,
          lat = BING_LAT,
          zoom = BING_ZOOM
        ) |>
        addControl(
          html = "No valid Bing tiles for this time window.",
          position = "topright"
        )
      
      map <- add_hurricane_to_map(
        map,
        selected,
        show = input$bing_show_hurricane
      )
      
      if (isTRUE(input$bing_show_cities)) {
        map <- add_city_arrows(map, cities)
      }
      
      return(map)
    }
    
    metric <- req(input$bing_metric)
    popup <- paste0(
      "<b>Bing Tile</b>",
      "<br>Quadkey: ", htmltools::htmlEscape(x$quadkey),
      switch(metric,
             "percent_change" = paste0(
               "<br>Percentage change from baseline: ",
               format_percent(x$percent_change)
             ),
             "n_difference" = paste0(
               "<br>Difference from baseline (users): ",
               x$n_difference_band
             ),
             "n_crisis" = ""
      ),
      "<br>Opted-in Facebook users: ",
      x$n_crisis_band
    )
    
    # Determine the map metric and its color scale.
    metric <- req(input$bing_metric)
    is_percentage <- identical(metric, "percent_change")
    is_total <- identical(metric, "n_crisis")
    
    if (is_total) {
      # A smooth purple scale applied to the LOWER bound of each public bin.
      # The open-ended 4,000+ bin is represented at the 4,000 scale limit.
      fill_colors <- total_palette(x$n_crisis_lower)
      legend_title <- 'Opted-in Facebook users'
    } else if (is_percentage) {
      palette <- bing_palette
      fill_colors <- palette(cap_values(x$percent_change, BING_CAP))
      legend_values <- c(-BING_CAP, 0, BING_CAP)
      legend_title <- "Population Change (%)"
      legend_lab <- labelFormat(suffix = "%")
    } else {
      palette <- bing_difference_palette
      fill_colors <- palette(cap_values(
        x$n_difference, bing_difference_cap
      ))
      legend_values <- c(-bing_difference_cap, 0, bing_difference_cap)
      legend_title <- "Binned difference (users)"
      legend_lab <- labelFormat(big.mark = ",", digits = 0)
    }
    
    # Keep your borderless Bing tiles and 0.93 opacity.
    map <- leaflet(
      data = x,
      options = leafletOptions(preferCanvas = TRUE)
    ) |>
      addProviderTiles(providers$Esri.WorldGrayCanvas) |>
      addRectangles(
        lng1 = ~tile_west,
        lat1 = ~tile_south,
        lng2 = ~tile_east,
        lat2 = ~tile_north,
        fillColor = fill_colors,
        fillOpacity = 0.93,
        stroke = FALSE,
        popup = popup,
        highlightOptions = highlightOptions(
          stroke = FALSE,
          fillOpacity = 1
        )
      ) |>
      setView(
        lng = BING_LNG,
        lat = BING_LAT,
        zoom = BING_ZOOM
      )

    # Continuous legend for opted-in users; other metrics keep their legends.
    if (is_total) {
      map <- map |>
        addLegend(
          pal = total_palette,
          values = c(APP_DATA$legend$total_min, APP_DATA$legend$total_max),
          position = 'bottomright',
          title = paste0(legend_title, ' (4,000+ max)'),
          labFormat = labelFormat(big.mark = ',', digits = 0),
          opacity = 1
        )
    } else {
      legend_ticks <- seq(min(legend_values), max(legend_values), length.out = 9)
      map <- map |>
        addLegend(
          colors = palette(legend_ticks),
          labels = if (is_percentage) {
            paste0(format(round(legend_ticks, 1), trim = TRUE), '%')
          } else {
            scales::comma(round(legend_ticks))
          },
          position = 'bottomright', title = legend_title, opacity = 1
        )
    }
    
    # Hurricane overlays above population tiles.
    map <- add_hurricane_to_map(
      map,
      selected,
      show = input$bing_show_hurricane
    )
    
    # NEW: City annotations above both the population and storm layers.
    if (isTRUE(input$bing_show_cities)) {
      map <- add_city_arrows(map, cities)
    }
    
    map
  })
  
  # ===========================================================================
  # COUNTY TIME SERIES
  # ===========================================================================
  
  time_series_data <- reactive({
    
    req(input$timeseries_counties)
    
    county_df |>
      filter(county_geoid %in% input$timeseries_counties) |>
      arrange(county_geoid, datetime)
  })
  
  output$county_timeseries <- renderPlotly({
    
    x <- time_series_data()
    req(nrow(x) > 0)
    
    metric <- req(input$timeseries_metric)
    
    req(metric %in% c(
      "n_crisis",
      "n_difference",
      "percent_change"
    ))
    
    metric_label <- switch(
      metric,
      "n_crisis" = "Facebook Users During Crisis (binned representatives)",
      "n_difference" = "Difference from Baseline (binned representatives)",
      "percent_change" = "Percent Change from Baseline (%)"
    )
    
    p <- plot_ly()
    
    for (geoid in unique(x$county_geoid)) {
      
      d <- x |>
        filter(
          county_geoid == geoid,
          is.finite(.data[[metric]])
        ) |>
        arrange(datetime)
      
      if (nrow(d) == 0) next
      
      county_name <- d$county_label[1]
      
      metric_text <- switch(
        metric,
        
        "n_crisis" = paste0(
          "Facebook Users During Crisis: ",
          d$n_crisis_band
        ),
        
        "n_difference" = paste0(
          "Difference from Baseline: ",
          d$n_difference_band
        ),
        
        "percent_change" = paste0(
          "Percent Change: ",
          format_percent(d$percent_change)
        )
      )
      
      hover <- paste0(
        "<b>", htmltools::htmlEscape(county_name), "</b><br>",
        format(
          d$datetime,
          "%b %d, %Y %I:%M %p",
          tz = TZ
        ),
        "<br>",
        metric_text
      )
      
      p <- p |>
        add_trace(
          x = d$datetime,
          y = if (metric == "percent_change") {
            d$percent_change
          } else {
            county_rounded_value(d[[metric]])
          },
          type = "scatter",
          mode = "lines+markers",
          name = county_name,
          text = hover,
          hoverinfo = "text",
          line = list(width = 2),
          marker = list(size = 5)
        )
    }
    
    p <- p |>
      layout(
        title = list(text = metric_label),
        
        xaxis = list(
          title = "Date and Time (Central)",
          type = "date"
        ),
        
        yaxis = list(
          title = metric_label,
          tickformat = if (metric == "percent_change") {
            ".1f"
          } else {
            ","
          }
        ),
        
        legend = list(
          orientation = "h",
          x = 0,
          y = -0.25
        ),
        
        hovermode = "closest",
        
        margin = list(
          l = 70,
          r = 30,
          t = 70,
          b = 110
        )
      )
    
    # Zero reference line for both difference metrics.
    if (metric %in% c("n_difference", "percent_change")) {
      
      p <- p |>
        layout(
          shapes = list(
            list(
              type = "line",
              xref = "paper",
              x0 = 0,
              x1 = 1,
              yref = "y",
              y0 = 0,
              y1 = 0,
              line = list(
                color = "#666666",
                width = 1,
                dash = "dash"
              )
            )
          )
        )
    }
    
    p
  })
}

# =============================================================================
# 14. RUN APPLICATION
# =============================================================================

shinyApp(
  ui = ui,
  server = server
)
