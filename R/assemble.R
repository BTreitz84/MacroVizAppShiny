panel_start <- as.Date("1920-01-01")
history_start <- as.Date("1919-01-01")
quarterly_fill_months <- 2

carry_forward <- function(values, max_gap) {
  last_seen <- cummax(ifelse(is.na(values), 0, seq_along(values)))
  months_since_seen <- seq_along(values) - last_seen
  carried <- values[pmax(last_seen, 1)]
  ifelse(last_seen > 0 & months_since_seen <= max_gap, carried, NA_real_)
}

cumulative_change <- function(returns, months) {
  observed <- which(!is.na(returns))
  result <- rep(NA_real_, length(returns))
  if (length(observed) == 0) return(result)

  span <- min(observed):max(observed)
  index <- cumprod(1 + replace(returns[span], is.na(returns[span]), 0))
  earlier <- c(rep(1, months), index)[seq_along(index)]
  result[span] <- index - earlier
  result
}

apply_transform <- function(values, transform) {
  switch(
    transform,
    none = values,
    cumulative_change_12m = cumulative_change(values / 100, 12),
    yoy_pct = (values / lag(values, 12) - 1) * 100,
    inverse_yoy_pct = apply_transform(1 / values, "yoy_pct"),
    stop("Unknown transform: ", transform)
  )
}

align_to_dates <- function(dates, observed_dates, observed_values) {
  observed_values[match(dates, observed_dates)]
}

fred_column <- function(observations, id, native_frequency, transform, dates) {
  series <- filter(observations, series_id == id)
  values <- align_to_dates(dates, series$date, series$value)
  if (native_frequency == "quarterly") {
    values <- carry_forward(values, quarterly_fill_months)
  }
  apply_transform(values, transform)
}

factor_column <- function(returns, source_name, factor_id, dates, transform = "none") {
  series <- filter(returns, source == source_name, source_id == factor_id)
  apply_transform(align_to_dates(dates, series$date, series$value), transform)
}

legacy_column <- function(legacy_workbook, legacy_name, dates) {
  align_to_dates(dates, legacy_workbook$DATE, legacy_workbook[[legacy_name]])
}

assemble_panel <- function(catalog, fred_observations, factor_returns, legacy_workbook, shock_months = NULL, shadow_rates = NULL) {
  last_date <- max(c(fred_observations$date, factor_returns$date))
  dates <- seq(history_start, last_date, by = "month")

  columns <- lapply(seq_len(nrow(catalog)), function(i) {
    row <- catalog[i, ]
    switch(
      row$source,
      fred = fred_column(fred_observations, row$source_id, row$native_frequency, row$transform, dates),
      legacy = legacy_column(legacy_workbook, row$legacy_name, dates),
      shocks = shock_column(shock_months, row$source_id, dates),
      shadow = shadow_column(shadow_rates, row$source_id, dates),
      factor_column(factor_returns, row$source, row$source_id, dates, row$transform)
    )
  })
  names(columns) <- catalog$label

  recession_values <- fred_column(fred_observations, recession_series_id, "monthly", "none", dates)

  bind_cols(tibble(date = dates, recession = recession_values == 1), as_tibble(columns)) |>
    filter(date >= panel_start)
}
