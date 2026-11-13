# airnow_helpers_formatted.R
# Purpose: AirNow AQI forecast data and category helpers.
# Source: RxSmoke Spot Screen & Superfog Screener.

# 1. AQI Category Colors ----

namedColors <- AirMonitor::US_AQI$colors_EPA

names(namedColors) <- c(
  AirMonitor::US_AQI$names_eng[1:2],
  "Unhealthy for Sensitive Groups",
  AirMonitor::US_AQI$names_eng[4:6]
)

# 2. Extract AQI Categories ----

extract_aqi_cat <- function(x) {
  vapply(
    x,
    function(txt) {
      tryCatch(
        {
          rvest::html_text(
            rvest::html_elements(
              xml2::read_html(txt),
              "i"
            )
          )[1]
        },
        error = function(e) NA_character_
      )
    },
    FUN.VALUE = character(1)
  )
}

# 3. Load AirNow Forecast KML ----

load_airnow_kml <- function(day = c("today", "tomorrow")) {
  day <- match.arg(day)
  
  kml_url <- if (day == "today") {
    "https://s3-us-west-1.amazonaws.com/files.airnowtech.org/airnow/today/forecast_today_usa.kml"
  } else {
    "https://s3-us-west-1.amazonaws.com/files.airnowtech.org/airnow/today/forecast_tomorrow_usa.kml"
  }
  
  sf_airnow <- sf::st_read(kml_url, quiet = TRUE) |>
    sf::st_zm()
  
  desc_col <- if ("description" %in% names(sf_airnow)) {
    "description"
  } else {
    "Description"
  }
  
  sf_airnow |>
    dplyr::mutate(
      aqi_cat = extract_aqi_cat(.data[[desc_col]]),
      aqi_color = unname(namedColors[aqi_cat])
    ) |>
    dplyr::filter(aqi_cat != "Good")
}