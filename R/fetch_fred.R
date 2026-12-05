recession_series_id <- "USREC"
fred_pause_seconds <- 0.25

read_fred_api_key <- function() {
  key <- Sys.getenv("FRED_API_KEY")
  key_file <- secrets_path("fred_api_key.txt")

  if (!nzchar(key) && file.exists(key_file)) {
    key <- trimws(readLines(key_file, n = 1, warn = FALSE))
  }
  if (!nzchar(key)) {
    stop("No FRED API key found. Set FRED_API_KEY in .Renviron or put the key in secrets/fred_api_key.txt")
  }
  key
}

fred_requests <- function(catalog) {
  catalog_for_source(catalog, "fred") |>
    transmute(series_id = source_id, native_frequency) |>
    bind_rows(tibble(series_id = recession_series_id, native_frequency = "monthly")) |>
    distinct()
}

fetch_fred_observations <- function(series_id, native_frequency, observation_end) {
  request <- list(series_id = series_id, observation_end = observation_end)
  if (native_frequency %in% c("daily", "weekly")) {
    request <- c(request, list(frequency = "m", aggregation_method = "avg"))
  }

  Sys.sleep(fred_pause_seconds)
  do.call(fredr::fredr_series_observations, request) |>
    select(series_id, date, value)
}

fetch_fred_info <- function(series_id) {
  Sys.sleep(fred_pause_seconds)
  fredr::fredr_series(series_id = series_id) |>
    transmute(
      series_id = id, title, units, frequency,
      observation_start, observation_end, last_updated
    )
}

download_fred <- function(requests, observation_end) {
  frequency_of <- function(series_id) requests$native_frequency[match(series_id, requests$series_id)]

  observations <- collect_fetches(
    requests$series_id,
    function(series_id) fetch_fred_observations(series_id, frequency_of(series_id), observation_end)
  )
  info <- collect_fetches(requests$series_id, fetch_fred_info)

  list(
    observations = observations$data,
    info = info$data,
    failures = bind_rows(observations$failures, info$failures)
  )
}
