here::i_am("update_data/update_factors.R")
invisible(lapply(list.files(here::here("R"), pattern = "\\.R$", full.names = TRUE), source))

started_at <- Sys.time()

download <- with_warning_log(download_factors())
downloaded <- download$value

write_factors_raw(downloaded, started_at)
append_update_meta(update_metadata(
  update_type = "factors",
  started_at = started_at,
  n_requested = length(factor_fetchers()),
  n_failed = nrow(downloaded$failures),
  first_obs = min(downloaded$returns$date),
  last_obs = max(downloaded$returns$date),
  observation_end = as.Date(NA),
  warnings = download$warnings
))
