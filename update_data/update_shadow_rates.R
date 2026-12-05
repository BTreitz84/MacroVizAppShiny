here::i_am("update_data/update_shadow_rates.R")
invisible(lapply(list.files(here::here("R"), pattern = "\\.R$", full.names = TRUE), source))

started_at <- Sys.time()
spec <- read_shadow_spec()

copied <- with_warning_log(copy_shadow_sources(spec))
fetched <- with_warning_log(read_shadow_rates(spec, shadow_raw_path()))
shadow_rates <- fetched$value$data
failures <- fetched$value$failures

write_shadow_rates_raw(shadow_rates, shadow_index(shadow_rates), failures, copied$value)
append_update_meta(update_metadata(
  update_type = "shadow_rates",
  started_at = started_at,
  n_requested = nrow(spec),
  n_failed = nrow(failures),
  first_obs = min(shadow_rates$date),
  last_obs = max(shadow_rates$date),
  observation_end = as.Date(NA),
  warnings = c(copied$warnings, fetched$warnings)
))
