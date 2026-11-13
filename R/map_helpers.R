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

      forecast_local_date = as.Date(
        lubridate::with_tz(
          issuanceTime,
          "America/New_York"
        )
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


# 3. Offset Duplicate Map Markers ----

offset_duplicate_points <- function(df, jitter_amount = 0.12) {
  if (base::nrow(df) == 0) return(df)

  df |>
    dplyr::mutate(
      issued_rank = dplyr::case_when(
        issued == "Today" ~ 1L,
        issued == "Yesterday" ~ 2L,
        TRUE ~ 3L
      )
    ) |>
    dplyr::group_by(lat, lon) |>
    dplyr::arrange(issued_rank, project_name, issuanceTime, .by_group = TRUE) |>
    dplyr::mutate(
      dup_n = dplyr::n(),
      dup_id = dplyr::row_number(),
      same_coord_today_yesterday = any(issued == "Today") & any(issued == "Yesterday")
    ) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      offset_lon = dplyr::case_when(
        same_coord_today_yesterday & issued == "Today" ~ lon - jitter_amount,
        same_coord_today_yesterday & issued == "Yesterday" ~ lon + jitter_amount,
        dup_n == 1 ~ lon,
        TRUE ~ lon + (jitter_amount * 0.75) * base::cos(2 * base::pi * (dup_id - 1) / dup_n)
      ),
      offset_lat = dplyr::case_when(
        same_coord_today_yesterday & issued == "Today" ~ lat + jitter_amount * 0.35,
        same_coord_today_yesterday & issued == "Yesterday" ~ lat - jitter_amount * 0.35,
        dup_n == 1 ~ lat,
        TRUE ~ lat + (jitter_amount * 0.75) * base::sin(2 * base::pi * (dup_id - 1) / dup_n)
      )
    ) |>
    dplyr::select(
      -issued_rank,
      -dup_n,
      -dup_id,
      -same_coord_today_yesterday
    )
}


# 4. Handle Spot Forecast Map Clicks ----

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
