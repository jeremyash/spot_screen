# Spot Screen — Selected Forecast Information Helpers
# Purpose: Render forecast issuance selection and superfog screening details.
# Supports screening diagnostics and forecasts with unavailable screening results.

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
  
  ## 1. Find Available Forecast Versions ----
  
  # Find issuances for the selected request and local date.
  
  clicked_idx <- base::which(
    forecast_df$forecast_version_id == clicked_id
  )
  
  if (base::length(clicked_idx) == 0) {
    return(NULL)
  }
  
  request_id <- get_forecast_request_id(
    forecast_df$spot_id[clicked_idx[1]]
  )
  
  forecast_dates <- get_local_issuance_date(
    forecast_df$issuanceTime,
    forecast_df$issuance_tz
  )
  
  selected_date <- forecast_dates[clicked_idx[1]]
  
  idx <- base::which(
    get_forecast_request_id(forecast_df$spot_id) == request_id &
      forecast_dates == selected_date
  )
  
  if (base::length(idx) == 0) {
    return(NULL)
  }
  
  ## 2. Sort Newest Issuance First ----
  
  idx <- idx[
    base::order(
      forecast_df$issuanceTime[idx],
      decreasing = TRUE
    )
  ]
  
  version_idx <- idx
  
  ## 3. Select Requested Forecast Version ----
  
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
  
  idx <- idx[1]
  
  selected_row <- forecast_df[idx, , drop = FALSE]
  
  ## 4. Identify Available Issuance Versions ----
  
  version_rows <- forecast_df[version_idx, , drop = FALSE] |>
    dplyr::arrange(dplyr::desc(issuanceTime))
  
  has_multiple_versions <- nrow(version_rows) > 1
  
  version_choices <- NULL
  
  if (
    has_multiple_versions &&
    "forecast_version_id" %in% names(version_rows)
  ) {
    
    version_labels <- format_issued_datetime(
      version_rows$issuanceTime,
      version_rows$issuance_tz
    )
    
    version_choices <- stats::setNames(
      version_rows$forecast_version_id,
      version_labels
    )
  }
  
  spot_url <- selected_row$nws_spot_url[1]
  project <- selected_row$project_name[1]
  sfog_df <- sfog_tables[[idx]]
  
  ## 5. Build Forecast Information Header ----
  
  issued_display <- format_issued_datetime(
    selected_row$issuanceTime[1],
    selected_row$issuance_tz[1]
  )
  
  # Build the shared forecast information header.
  forecast_header <- htmltools::tagList(
    
    htmltools::h3(
      style = "font-weight:bold; font-size:24px;",
      project
    ),
    
    # Forecast issuance selector.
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
    )
  )
  
  ## 6. Handle Unavailable Screening Results ----
  
  # Maintain compatibility with previously published caches.
  screening_status <- if (
    "screening_status" %in% base::names(selected_row)
  ) {
    selected_row$screening_status[1]
  } else {
    NA_character_
  }
  
  if (base::is.na(screening_status)) {
    screening_status <- if (
      base::is.null(sfog_df) ||
      base::nrow(sfog_df) == 0L
    ) {
      "parse_error"
    } else {
      "available"
    }
  }
  
  # Prevent missing or empty tables from being classified as minimal concern.
  if (
    screening_status == "available" &&
    (
      base::is.null(sfog_df) ||
      base::nrow(sfog_df) == 0L
    )
  ) {
    screening_status <- "parse_error"
  }
  
  if (screening_status != "available") {
    
    # Define screening-unavailable headings and explanations.
    screening_messages <- list(
      no_hourly_data = list(
        heading = "No Tabular Forecast Data",
        message = paste0(
          "The spot forecast does not contain the tabular ",
          "weather data needed to evaluate superfog potential."
        )
      ),
      missing_variables = list(
        heading = "Missing Weather Variables",
        message = paste0(
          "The forecast tables do not contain all the weather ",
          "variables needed to evaluate superfog potential."
        )
      ),
      incomplete_data = list(
        heading = "Incomplete Weather Data",
        message = paste0(
          "One or more required weather variables contain ",
          "missing values during the overnight screening period."
        )
      ),
      no_overnight_data = list(
        heading = "No Overnight Forecast Data",
        message = paste0(
          "The forecast tables do not contain weather data ",
          "within the overnight screening period ",
          "(1800–0800 local time)."
        )
      ),
      parse_error = list(
        heading = "Processing Error",
        message = paste0(
          "The tabular weather data could not be processed ",
          "for superfog screening."
        )
      )
    )
    
    screening_message <- screening_messages[[screening_status]]
    
    if (base::is.null(screening_message)) {
      screening_message <- screening_messages$parse_error
    }
    
    # Translate diagnostic variable names into readable descriptions.
    variable_labels <- c(
      SKY = "Cloud Cover",
      TEMP = "Temperature",
      RH = "Relative Humidity",
      WIND = "Wind Speed"
    )
    
    diagnostic_display <- NULL
    
    if (
      screening_status %in% c(
        "missing_variables",
        "incomplete_data"
      ) &&
      "screening_missing_vars" %in% base::names(selected_row)
    ) {
      diagnostic_vars <- selected_row$screening_missing_vars[1]
      
      if (
        !base::is.na(diagnostic_vars) &&
        base::nzchar(diagnostic_vars)
      ) {
        diagnostic_codes <- base::trimws(
          base::strsplit(diagnostic_vars, ",")[[1]]
        )
        
        diagnostic_labels <- variable_labels[diagnostic_codes]
        
        diagnostic_labels <- diagnostic_labels[
          !base::is.na(diagnostic_labels)
        ]
        
        if (base::length(diagnostic_labels) > 0L) {
          diagnostic_heading <- if (
            screening_status == "missing_variables"
          ) {
            "Missing variables: "
          } else {
            "Incomplete variables: "
          }
          
          diagnostic_display <- htmltools::div(
            style = "margin-top:8px;",
            htmltools::strong(diagnostic_heading),
            base::paste(diagnostic_labels, collapse = ", ")
          )
        }
      }
    }
    
    # Display a neutral message without a screening recommendation.
    return(
      htmltools::tagList(
        
        forecast_header,
        
        htmltools::div(
          style = paste0(
            "border:2px solid #999999;",
            "background-color:#FFFFFF;",
            "color:black;",
            "padding:12px;",
            "font-size:15px;",
            "margin:10px;"
          ),
          
          htmltools::div(
            style = paste0(
              "font-weight:bold;",
              "font-size:18px;",
              "margin-bottom:6px;"
            ),
            base::paste0(
              "Unable to Screen — ",
              screening_message$heading
            )
          ),
          
          htmltools::div(
            screening_message$message
          ),
          
          diagnostic_display,
          
          htmltools::div(
            style = "margin-top:8px;",
            htmltools::HTML(
              paste0(
                "Please consult your ",
                as.character(
                  htmltools::a(
                    "spot forecast",
                    href = spot_url,
                    target = "_blank"
                  )
                ),
                "."
              )
            )
          )
        )
      )
    )
  }
  
  ## 7. Evaluate Superfog Screening Results ----
  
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
  
  ## 8. Build Screening Table ----
    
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
  
  ## 9. Render Selected Forecast Information ----
  
  htmltools::tagList(
    
    forecast_header,
    
    sfog_box,
    
    htmltools::div(
      class = "sa-screening-table",
      htmltools::HTML(base::as.character(kbl_table))
    ),
    
    # Screening category legend.
    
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