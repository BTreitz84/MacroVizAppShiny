here::i_am("update_data/update_fred.R")
invisible(lapply(list.files(here::here("R"), pattern = "\\.R$", full.names = TRUE), source))

started_at <- Sys.time()
observation_end <- last_complete_month_end()

fredr::fredr_set_key(read_fred_api_key())
requests <- fred_requests(read_catalog())

download <- with_warning_log(download_fred(requests, observation_end))
downloaded <- download$value

write_fred_raw(downloaded)
append_update_meta(update_metadata(
  update_type = "fred",
  started_at = started_at,
  n_requested = nrow(requests),
  n_failed = nrow(downloaded$failures),
  first_obs = min(downloaded$observations$date),
  last_obs = max(downloaded$observations$date),
  observation_end = observation_end,
  warnings = download$warnings
))
