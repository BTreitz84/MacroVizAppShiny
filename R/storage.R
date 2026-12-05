panel_file <- "macro_panel.parquet"
build_meta_file <- "build_meta.parquet"
build_issues_file <- "build_issues.csv"
update_meta_file <- "update_meta.parquet"

write_with_directory <- function(path, write_one) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  write_one(path)
}

append_parquet_rows <- function(new_rows, path) {
  previous_rows <- if (file.exists(path)) read_parquet(path, mmap = FALSE) else NULL
  write_with_directory(path, function(p) write_parquet(bind_rows(previous_rows, new_rows), p))
}

read_panel <- function() {
  read_parquet(processed_data_path(panel_file), mmap = FALSE) |>
    add_decade()
}

read_latest_build <- function() {
  read_parquet(processed_data_path(build_meta_file), mmap = FALSE) |>
    slice_max(timestamp, n = 1, with_ties = FALSE)
}

write_panel <- function(panel) {
  write_with_directory(processed_data_path(panel_file), function(p) write_parquet(panel, p))
}

write_build_issues <- function(issues) {
  write_with_directory(processed_data_path(build_issues_file), function(p) write_csv(issues, p))
}

append_build_meta <- function(build_meta) {
  append_parquet_rows(build_meta, processed_data_path(build_meta_file))
}

read_fred_observations <- function() {
  read_parquet(raw_data_path("fred", "fred_observations.parquet"))
}

write_fred_raw <- function(downloaded) {
  write_with_directory(raw_data_path("fred", "fred_observations.parquet"), function(p) write_parquet(downloaded$observations, p))
  write_with_directory(raw_data_path("fred", "fred_series_info.parquet"), function(p) write_parquet(downloaded$info, p))
  write_with_directory(raw_data_path("fred", "fred_failures.csv"), function(p) write_csv(downloaded$failures, p))
}

read_factor_returns <- function() {
  read_parquet(raw_data_path("factors", "factor_returns.parquet"))
}

write_factors_raw <- function(downloaded, fetched_at) {
  write_with_directory(raw_data_path("factors", "factor_returns.parquet"), function(p) write_parquet(downloaded$returns, p))
  write_with_directory(
    raw_data_path("factors", "factor_series_info.parquet"),
    function(p) write_parquet(summarise_factor_returns(downloaded$returns, fetched_at), p)
  )
  write_with_directory(raw_data_path("factors", "factor_failures.csv"), function(p) write_csv(downloaded$failures, p))
}

read_shock_events_raw <- function() {
  read_parquet(raw_data_path("shocks", "shock_events.parquet"))
}

write_shocks_raw <- function(events, monthly, index, validation, failures, files) {
  write_with_directory(raw_data_path("shocks", "shock_events.parquet"), function(p) write_parquet(events, p))
  write_with_directory(raw_data_path("shocks", "shock_monthly.parquet"), function(p) write_parquet(monthly, p))
  write_with_directory(raw_data_path("shocks", "shock_series_index.csv"), function(p) write_csv(index, p))
  write_with_directory(raw_data_path("shocks", "shock_validation.csv"), function(p) write_csv(validation, p))
  write_with_directory(raw_data_path("shocks", "shock_failures.csv"), function(p) write_csv(failures, p))
  write_with_directory(raw_data_path("shocks", "shock_source_files.csv"), function(p) write_csv(files, p))
}

read_shadow_rates_raw <- function() {
  read_parquet(raw_data_path("shadow_rates", "shadow_rates.parquet"))
}

write_shadow_rates_raw <- function(shadow_rates, index, failures, files) {
  write_with_directory(raw_data_path("shadow_rates", "shadow_rates.parquet"), function(p) write_parquet(shadow_rates, p))
  write_with_directory(raw_data_path("shadow_rates", "shadow_series_index.csv"), function(p) write_csv(index, p))
  write_with_directory(raw_data_path("shadow_rates", "shadow_failures.csv"), function(p) write_csv(failures, p))
  write_with_directory(raw_data_path("shadow_rates", "shadow_source_files.csv"), function(p) write_csv(files, p))
}

append_update_meta <- function(update_meta) {
  append_parquet_rows(update_meta, raw_data_path(update_meta_file))
}

latest_update_run <- function(type) {
  read_parquet(raw_data_path(update_meta_file), mmap = FALSE) |>
    filter(update_type == type) |>
    slice_max(timestamp, n = 1, with_ties = FALSE)
}
