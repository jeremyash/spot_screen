# Spot Screen — Map Helper Functions
# Purpose: Group forecast issuances, offset map markers, and handle marker clicks.
# Formatting-only revision; executable code unchanged.

# 1. Extract NWS Forecast Request ID ----

get_forecast_request_id <- function(spot_id) {

  sub(
    "\\.[0-9]+$",
    "",
    as.character(spot_id)
  )

}

# 2. Select Latest Issuance by Request and Local Date ----

latest_spot_forecasts <- function(df) {

  if (nrow(df) == 0) {
    return(df)
  }

  df |>
    dplyr::mutate(
      forecast_request_id = get_forecast_request_id(spot_id),

      forecast_local_date = get_local_issuance_date(
        issuanceTime,
        issuance_tz
      )
    ) |>
    dplyr::arrange(
      forecast_request_id,
      forecast_local_date,
      dplyr::desc(issuanceTime)
    ) |>
    dplyr::distinct(
      forecast_request_id,
      forecast_local_date,
      .keep_all = TRUE
    )
}

# 3. Handle Spot Forecast Map Clicks ----

handle_burn_click <- function(click, selected_burn_id) {
  shiny::req(click$id)

  selected_burn_id(click$id)

  leaflet::leafletProxy("forecast_map") |>
    leaflet::setView(
      lng = click$lng,
      lat = click$lat,
      zoom = 8
    )
}
