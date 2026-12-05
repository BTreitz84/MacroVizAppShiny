with_warning_log <- function(code) {
  warning_messages <- character()
  value <- withCallingHandlers(
    code,
    warning = function(w) {
      warning_messages <<- c(warning_messages, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(value = value, warnings = warning_messages)
}

current_git_commit <- function() {
  output <- tryCatch(
    suppressWarnings(system2("git", c("rev-parse", "HEAD"), stdout = TRUE, stderr = FALSE)),
    error = function(e) character()
  )
  if (length(output) == 0 || !is.null(attr(output, "status"))) NA_character_ else output
}

update_metadata <- function(update_type, started_at, n_requested, n_failed,
                            first_obs, last_obs, observation_end, warnings) {
  tibble(
    run_id = format(started_at, "%Y%m%d-%H%M%S"),
    timestamp = started_at,
    update_type = update_type,
    git_commit = current_git_commit(),
    n_requested = n_requested,
    n_failed = n_failed,
    first_obs = first_obs,
    last_obs = last_obs,
    observation_end = observation_end,
    runtime_seconds = as.numeric(difftime(Sys.time(), started_at, units = "secs")),
    warnings = paste(warnings, collapse = " | ")
  )
}

build_metadata <- function(panel, issues, catalog, legacy_path, started_at, warnings,
                           min_obs, max_stale_months, extreme_value_threshold) {
  fred_run <- latest_update_run("fred")
  factors_run <- latest_update_run("factors")
  shocks_run <- latest_update_run("shocks")
  shadow_run <- latest_update_run("shadow_rates")

  tibble(
    run_id = format(started_at, "%Y%m%d-%H%M%S"),
    timestamp = started_at,
    git_commit = current_git_commit(),
    fred_update_run_id = fred_run$run_id,
    factors_update_run_id = factors_run$run_id,
    shocks_update_run_id = shocks_run$run_id,
    shadow_rates_update_run_id = shadow_run$run_id,
    data_vintage = as.Date(min(fred_run$timestamp, factors_run$timestamp, shocks_run$timestamp, shadow_run$timestamp)),
    legacy_file = basename(legacy_path),
    legacy_md5 = unname(tools::md5sum(legacy_path)),
    sample_start = min(panel$date),
    sample_end = max(panel$date),
    n_obs = nrow(panel),
    n_variables = length(variable_columns(panel)),
    n_legacy_variables = sum(catalog$source == "legacy"),
    n_issues = nrow(issues),
    min_obs = min_obs,
    max_stale_months = max_stale_months,
    extreme_value_threshold = extreme_value_threshold,
    runtime_seconds = as.numeric(difftime(Sys.time(), started_at, units = "secs")),
    warnings = paste(warnings, collapse = " | ")
  )
}
