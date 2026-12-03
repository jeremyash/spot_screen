# cache_helpers_formatted.R
# Purpose: Download and format spot forecast cache data.
# Source: RxSmoke Spot Screen & Superfog Screener.

# 1. Download Spot Forecast Cache ----

download_remote_cache <- function(url) {

  tf <- tempfile(fileext = ".rds")

  on.exit(unlink(tf), add = TRUE)

  resp <- httr2::request(url) |>
    httr2::req_timeout(10) |>
    httr2::req_perform()

  writeBin(httr2::resp_body_raw(resp), tf)

  x <- readRDS(tf)

  if (!all(c("forecast_df", "sfog_tables", "last_refresh") %in% names(x))) {
    stop("Remote cache is missing one or more required objects: forecast_df, sfog_tables, last_refresh")
  }

  x
}

# 2. Determine Local Forecast Issuance Date ----

get_local_issuance_date <- function(x, tz) {

  dates <- vapply(
    seq_along(x),
    function(i) {
      as.numeric(as.Date(x[i], tz = tz[i]))
    },
    numeric(1)
  )

  as.Date(dates, origin = "1970-01-01")
}

# 3. Format Forecast Issuance Time ----

format_issued_datetime <- function(x, tz) {

  vapply(
    seq_along(x),
    function(i) {
      format(
        x[i],
        format = "%Y-%m-%d %H:%M %Z",
        tz = tz[i]
      )
    },
    character(1)
  )
}
