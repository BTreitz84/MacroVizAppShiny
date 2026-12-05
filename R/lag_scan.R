max_scan_lag_months <- 24
min_obs_for_scan <- 24

lag_scan <- function(panel, x_var, y_var, max_lag = max_scan_lag_months,
                     start = min(panel$date), end = max(panel$date), method = "pearson", control = NULL) {
  scan_one_lag <- function(lag) {
    pair <- prepare_pair(
      panel, x_var, y_var,
      x_lag = max(lag, 0), y_lag = max(-lag, 0),
      start = start, end = end, control = control
    )
    tibble(
      lag = lag,
      n = nrow(pair),
      r = if (nrow(pair) >= min_obs_for_scan) safe_correlation(pair$x, pair$y, method) else NA_real_
    )
  }

  bind_rows(lapply(-max_lag:max_lag, scan_one_lag))
}

strongest_lag <- function(scan) {
  scan |>
    filter(!is.na(r)) |>
    slice_max(abs(r), n = 1, with_ties = FALSE)
}

describe_lead <- function(lag, x_name, y_name) {
  months <- paste(abs(lag), if (abs(lag) == 1) "month" else "months")

  if (lag > 0) {
    paste(x_name, "leads", y_name, "by", months)
  } else if (lag < 0) {
    paste(y_name, "leads", x_name, "by", months)
  } else {
    paste(x_name, "and", y_name, "move together, with no lead")
  }
}
