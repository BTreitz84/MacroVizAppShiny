here::i_am("scripts/build_data.R")
invisible(lapply(list.files(here::here("R"), pattern = "\\.R$", full.names = TRUE), source))

legacy_file <- "macro_data_2023-04.xlsx"
min_obs <- 60
max_stale_months <- 12
extreme_value_threshold <- 50

started_at <- Sys.time()
legacy_path <- raw_data_path(legacy_file)
catalog <- read_catalog()
fred_observations <- read_fred_observations()
factor_returns <- read_factor_returns()
shock_events <- read_shock_events_raw()
shock_months <- monthly_shocks(shock_events)
shadow_rates <- read_shadow_rates_raw()

panel_build <- with_warning_log({
  assert_catalog_is_consistent(catalog)
  assert_sources_complete(catalog, fred_observations, factor_returns, shock_events, shadow_rates)
  legacy_workbook <- read_legacy_workbook(legacy_path)
  assert_legacy_names_exist(legacy_workbook, catalog)
  panel <- assemble_panel(catalog, fred_observations, factor_returns, legacy_workbook, shock_months, shadow_rates)
  assert_monthly_dates(panel)
})

panel <- panel_build$value
event_variables <- filter(catalog, source == "shocks")$label
issues <- run_quality_checks(select(panel, -all_of(event_variables)), min_obs, max_stale_months, extreme_value_threshold)

write_panel(panel)
write_build_issues(issues)
append_build_meta(build_metadata(
  panel, issues, catalog, legacy_path, started_at, panel_build$warnings,
  min_obs, max_stale_months, extreme_value_threshold
))
