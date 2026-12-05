issue_table <- function(check = character(), variable = character(), detail = character()) {
  tibble(check = check, variable = variable, detail = detail)
}

summarise_coverage <- function(panel) {
  observed <- panel |>
    select(date, all_of(variable_columns(panel))) |>
    pivot_longer(-date, names_to = "variable", values_to = "value") |>
    filter(!is.na(value)) |>
    group_by(variable) |>
    summarise(n_obs = n(), first_obs = min(date), last_obs = max(date), .groups = "drop")

  tibble(variable = variable_columns(panel)) |>
    left_join(observed, by = "variable") |>
    mutate(n_obs = coalesce(n_obs, 0L))
}

check_empty_variables <- function(coverage) {
  empty <- filter(coverage, n_obs == 0)
  issue_table("empty_variable", empty$variable, "no observations")
}

check_short_history <- function(coverage, min_obs) {
  short <- filter(coverage, n_obs > 0, n_obs < min_obs)
  issue_table("short_history", short$variable, paste0(short$n_obs, " observations, fewer than ", min_obs))
}

check_stale_variables <- function(coverage, panel_end, max_stale_months) {
  months_stale <- function(last_obs) {
    (as.integer(format(panel_end, "%Y")) - as.integer(format(last_obs, "%Y"))) * 12 +
      as.integer(format(panel_end, "%m")) - as.integer(format(last_obs, "%m"))
  }

  stale <- coverage |>
    filter(n_obs > 0) |>
    mutate(months_stale = months_stale(last_obs)) |>
    filter(months_stale > max_stale_months)

  issue_table(
    "stale_variable",
    stale$variable,
    paste0("last observation ", format(stale$last_obs, "%Y-%m"), ", ", stale$months_stale, " months before panel end")
  )
}

check_extreme_values <- function(panel, threshold) {
  spread_of_extremes <- function(values) {
    values <- values[!is.na(values)]
    typical_spread <- IQR(values)
    if (length(values) < 2 || typical_spread == 0) return(0)
    max(abs(values - median(values))) / typical_spread
  }

  extremes <- panel |>
    select(all_of(variable_columns(panel))) |>
    summarise(across(everything(), spread_of_extremes)) |>
    pivot_longer(everything(), names_to = "variable", values_to = "extreme_ratio") |>
    filter(extreme_ratio > threshold)

  issue_table(
    "extreme_values",
    extremes$variable,
    paste0("largest deviation is ", round(extremes$extreme_ratio), " times the interquartile range")
  )
}

run_quality_checks <- function(panel, min_obs, max_stale_months, extreme_value_threshold) {
  coverage <- summarise_coverage(panel)

  bind_rows(
    check_empty_variables(coverage),
    check_short_history(coverage, min_obs),
    check_stale_variables(coverage, max(panel$date), max_stale_months),
    check_extreme_values(panel, extreme_value_threshold)
  )
}
