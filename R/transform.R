add_decade <- function(panel) {
  decade_start <- as.integer(format(panel$date, "%Y")) %/% 10 * 10
  mutate(panel, decade = factor(decade_start))
}

prepare_pair <- function(panel, x_var, y_var, x_lag = 0, y_lag = 0,
                         start = min(panel$date), end = max(panel$date), control = NULL) {
  pair <- panel |>
    transmute(
      date,
      decade,
      recession,
      x = lag(.data[[x_var]], x_lag),
      y = lag(.data[[y_var]], y_lag),
      z = if (is.null(control)) 0 else .data[[control]]
    ) |>
    filter(date >= start, date <= end, !is.na(x), !is.na(y), !is.na(z))

  if (is.null(control)) select(pair, -z) else remove_control_effect(pair)
}

swap_selection <- function(first_var, second_var, first_lag, second_lag) {
  tibble(x_var = second_var, y_var = first_var, x_lag = second_lag, y_lag = first_lag)
}

series_long <- function(panel, variables, start, end) {
  panel |>
    filter(date >= start, date <= end) |>
    select(date, all_of(unique(variables))) |>
    drop_na() |>
    pivot_longer(-date, names_to = "variable", values_to = "value")
}

month_after <- function(dates) {
  as.Date(vapply(dates, function(d) seq(d, by = "month", length.out = 2)[2], numeric(1)))
}

recession_spells <- function(dates, recession_flags) {
  runs <- rle(replace_na(recession_flags, FALSE))
  last_index <- cumsum(runs$lengths)
  first_index <- last_index - runs$lengths + 1

  tibble(
    start = dates[first_index],
    end = month_after(dates[last_index]),
    is_recession = runs$values
  ) |>
    filter(is_recession) |>
    select(start, end)
}
