here::i_am("update_data/update_shocks.R")
invisible(lapply(list.files(here::here("R"), pattern = "\\.R$", full.names = TRUE), source))

started_at <- Sys.time()
spec <- read_shock_spec()
source_folder <- shock_source_folder()

copied <- with_warning_log(copy_shock_sources(spec, source_folder))
fetched <- with_warning_log(read_shock_events(spec, shock_raw_path()))
events <- fetched$value$data
failures <- fetched$value$failures

monthly <- monthly_shocks(events)
validation <- shock_validation(monthly, shock_raw_path())

write_shocks_raw(events, monthly, shock_index(events), validation, failures, copied$value)
append_update_meta(update_metadata(
  update_type = "shocks",
  started_at = started_at,
  n_requested = nrow(spec),
  n_failed = nrow(failures),
  first_obs = min(events$date),
  last_obs = max(events$date),
  observation_end = as.Date(NA),
  warnings = c(copied$warnings, fetched$warnings)
))
