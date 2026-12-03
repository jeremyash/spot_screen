# Spot Screen — Selected Forecast Information Helpers
# Purpose: Render forecast issuance selection and superfog screening details.
# Formatting-only revision; executable code unchanged.

build_selected_info <- function(
    prompt_text,
    selected_burn_id,
    cache_data,
    selected_version_id = NULL,
    version_input_id = "forecast_version_map"
) {
  clicked_id <- selected_burn_id

  if (base::is.null(clicked_id)) {
    return(
      htmltools::div(
        class = "sa-empty-state sa-fade-in",
        htmltools::div(
          class = "sa-empty-state-text",
          prompt_text
        )
      )
    )
  }

  forecast_df <- cache_data$forecast_df
  sfog_tables <- cache_data$sfog_tables

  ## 1. Find available forecast versions ----

  # Find issuances for the selected request and local date ----

  clicked_idx <- base::which(
    forecast_df$forecast_version_id == clicked_id
  )
  
  if (base::length(clicked_idx) == 0) {
    return(NULL)
  }
  
  request_id <- get_forecast_request_id(
    forecast_df$spot_id[clicked_idx[1]]
  )

  selected_date <- as.Date(
    lubridate::with_tz(
      forecast_df$issuanceTime[clicked_idx[1]],
      "America/New_York"
    )
  )

  forecast_dates <- as.Date(
    lubridate::with_tz(
      forecast_df$issuanceTime,
      "America/New_York"
    )
  )

  idx <- base::which(
    get_forecast_request_id(forecast_df$spot_id) == request_id &
      forecast_dates == selected_date
  )

  if (base::length(idx) == 0) {
    return(NULL)
  }

  ## 2. Sort newest issuance first ----

  idx <- idx[
    base::order(
      forecast_df$issuanceTime[idx],
      decreasing = TRUE
    )
  ]

  ## 3. Select requested version or default to newest ----

  if (
    !base::is.null(selected_version_id) &&
    "forecast_version_id" %in% base::names(forecast_df)
  ) {

    matching_idx <- idx[
      !base::is.na(forecast_df$forecast_version_id[idx]) &
        forecast_df$forecast_version_id[idx] == selected_version_id
    ]

    if (base::length(matching_idx) > 0) {
      idx <- matching_idx
    }
  }

  version_idx <- base::which(
    get_forecast_request_id(forecast_df$spot_id) == request_id &
      forecast_dates == selected_date
  )

  idx <- idx[1]

  selected_row <- forecast_df[idx, , drop = FALSE]

  ## 4. Identify available issuance versions ----

  version_rows <- forecast_df[version_idx, , drop = FALSE] |>
    dplyr::arrange(dplyr::desc(issuanceTime))

  has_multiple_versions <- nrow(version_rows) > 1

  version_choices <- NULL

  if (
    has_multiple_versions &&
    "forecast_version_id" %in% names(version_rows)
  ) {

    version_labels <- vapply(
      seq_len(nrow(version_rows)),
      function(i) {
        format_issued_datetime(
          version_rows$issuanceTime[i]
        )
      },
      character(1)
    )

    version_choices <- stats::setNames(
      version_rows$forecast_version_id,
      version_labels
    )
  }

  spot_url <- selected_row$nws_spot_url[1]
  project <- selected_row$project_name[1]
  sfog_df <- sfog_tables[[idx]]

  ## 5. Format selected forecast issuance ----

  issued_display <- format_issued_datetime(
    selected_row$issuanceTime[1]
  )

  if (base::is.null(sfog_df)) {
    return(
      htmltools::HTML(base::paste0(
        'Unable to screen. Please consult your <a href="',
        spot_url,
        '" target="_blank">spot forecast</a>.'
      ))
    )
  }

  sfog_status <- sfog_df |>
    dplyr::rowwise() |>
    dplyr::mutate(
      critical_count = base::sum(
        dplyr::c_across(
          c(sky_screen, temp_screen, rh_screen, wind_screen)
        ) %in% c("critical", "watch_out")
      )
    ) |>
    dplyr::ungroup()

  total_max <- base::max(sfog_status$critical_count, na.rm = TRUE)

  if (total_max == 4) {

    sfog_box <- htmltools::div(
      style = "border:4px solid red; background-color:#FFDADA; color:black; padding:12px; font-size:15px; margin:10px;",

      htmltools::div(
        style = "font-weight:bold; font-size:18px; margin-bottom:6px;",
        "PB Piedmont Required"
      ),

      htmltools::HTML(
        'Superfog criteria have been met. Please run a <a href="https://piedmont.dri.edu/" target="_blank">PB Piedmont model</a>.'
      )
    )

  } else if (total_max == 3) {

    sfog_box <- htmltools::div(
      style = "border:4px solid orange; background-color:#FFE8CC; color:black; padding:12px; font-size:15px; margin:10px;",

      htmltools::div(
        style = "font-weight:bold; font-size:18px; margin-bottom:6px;",
        "PB Piedmont Recommended"
      ),

      htmltools::HTML(
        'Most superfog criteria have been met. Running a <a href="https://piedmont.dri.edu/" target="_blank">PB Piedmont model</a> is recommended.'
      )
    )

  } else {

    sfog_box <- htmltools::div(
      style = "border:4px solid #777777; background-color:#D9D9D9; color:black; padding:12px; font-size:15px; margin:10px;",

      htmltools::div(
        style = "font-weight:bold; font-size:18px; margin-bottom:6px;",
        "PB Piedmont Not Required"
      ),

      "Superfog criteria have not been met."
    )
  }

  kbl_table <- sfog_df |>
    dplyr::mutate(

      SKY = kableExtra::cell_spec(
        SKY,
        format = "html",
        extra_css = base::sapply(sky_screen, function(v) {

          css <- if (v == "critical") {
            "background-color:#CA0020;color:white;font-weight:bold;text-align:center;"
          } else if (v == "watch_out") {
            "background-color:#FFDA00;color:black;font-weight:bold;text-align:center;"
          } else {
            "background-color:#D9D9D9;color:black;font-weight:bold;text-align:center;"
          }

          base::paste0(
            "display:block;width:100%;height:100%;",
            css
          )
        })
      ),

      TEMP = kableExtra::cell_spec(
        TEMP,
        format = "html",
        extra_css = base::sapply(temp_screen, function(v) {

          css <- if (v == "critical") {
            "background-color:#CA0020;color:white;font-weight:bold;text-align:center;"
          } else if (v == "watch_out") {
            "background-color:#FFDA00;color:black;font-weight:bold;text-align:center;"
          } else {
            "background-color:#D9D9D9;color:black;font-weight:bold;text-align:center;"
          }

          base::paste0(
            "display:block;width:100%;height:100%;",
            css
          )
        })
      ),

      RH = kableExtra::cell_spec(
        RH,
        format = "html",
        extra_css = base::sapply(rh_screen, function(v) {

          css <- if (v == "critical") {
            "background-color:#CA0020;color:white;font-weight:bold;text-align:center;"
          } else if (v == "watch_out") {
            "background-color:#FFDA00;color:black;font-weight:bold;text-align:center;"
          } else {
            "background-color:#D9D9D9;color:black;font-weight:bold;text-align:center;"
          }

          base::paste0(
            "display:block;width:100%;height:100%;",
            css
          )
        })
      ),

      WIND = kableExtra::cell_spec(
        WIND,
        format = "html",
        extra_css = base::sapply(wind_screen, function(v) {

          css <- if (v == "critical") {
            "background-color:#CA0020;color:white;font-weight:bold;text-align:center;"
          } else if (v == "watch_out") {
            "background-color:#FFDA00;color:black;font-weight:bold;text-align:center;"
          } else {
            "background-color:#D9D9D9;color:black;font-weight:bold;text-align:center;"
          }

          base::paste0(
            "display:block;width:100%;height:100%;",
            css
          )
        })
      )
    ) |>
    dplyr::select(
      DATETIME,
      TEMP,
      RH,
      WIND,
      SKY
    ) |>
    kableExtra::kbl(
      escape = FALSE,
      align = "c",
      col.names = c(
        "DATE-TIME",
        "Temperature<br>(°F)",
        "Relative<br>Humidity (%)",
        "Wind<br>Speed (mph)",
        "Cloud<br>Cover (%)"
      )
    ) |>
    kableExtra::kable_styling(
      full_width = FALSE,
      font_size = 16
    )

  htmltools::tagList(

    htmltools::h3(
      style = "font-weight:bold; font-size:24px;",
      project
    ),

    # Forecast issuance selector ----

    if (!base::is.null(version_choices)) {

      htmltools::div(
        style = "margin-bottom:15px;",

        shiny::selectInput(
          inputId = version_input_id,
          label = "Forecast Issuance",
          choices = version_choices,
          selected = selected_row$forecast_version_id[1],
          width = "100%"
        )
      )

    },

    htmltools::div(
      style = "margin-bottom:6px; font-size:16px;",
      htmltools::a(
        "Full Spot Weather Forecast",
        href = spot_url,
        target = "_blank"
      )
    ),

    htmltools::div(
      style = "margin-bottom:10px; font-size:16px; color:#555;",
      base::paste0("Date Issued: ", issued_display)
    ),

    sfog_box,

    htmltools::div(
      class = "sa-screening-table",
      htmltools::HTML(base::as.character(kbl_table))
    ),

    # Screening category legend ----

    htmltools::div(
      style = paste0(
        "display:flex;",
        "flex-wrap:wrap;",
        "justify-content:center;",
        "gap:8px;",
        "margin-top:12px;",
        "font-size:15px;"
      ),

      htmltools::span(
        style = paste0(
          "background-color:#CA0020;",
          "color:white;",
          "padding:8px 12px;",
          "font-weight:bold;",
          "white-space:nowrap;"
        ),
        "Critical"
      ),

      htmltools::span(
        style = paste0(
          "background-color:#FFDA00;",
          "color:black;",
          "padding:8px 12px;",
          "font-weight:bold;",
          "white-space:nowrap;"
        ),
        "Watch Out"
      ),

      htmltools::span(
        style = paste0(
          "background-color:#D9D9D9;",
          "color:black;",
          "padding:8px 12px;",
          "font-weight:bold;",
          "white-space:nowrap;"
        ),
        "Minimal Concern"
      )
    )
  )
}