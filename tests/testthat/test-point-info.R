point_row <- function() {
  tibble(date = as.Date("1980-03-01"), x = 1234.5, y = -0.256)
}

test_that("point_description names the month, the values and the lagged source month", {
  expect_equal(
    point_description(point_row(), "Rates", "Inflation"),
    c("Mar 1980", "Rates: 1,234.50", "Inflation: -0.26")
  )
  expect_equal(
    point_description(point_row(), "Rates", "Inflation", x_lag = 3, y_lag = 1)[2:3],
    c("Rates (Dec 1979): 1,234.50", "Inflation (Feb 1980): -0.26")
  )
  expect_equal(point_description(point_row(), "Rates", "Inflation", smoothing = 12)[1], "12-month average to Mar 1980")
})

test_that("the selected month adds a marker only when that month is plotted", {
  pair <- prepare_pair(leading_panel(3), "x_series", "y_series")
  palette <- plot_palette("light")
  chosen <- pair$date[10]

  expect_length(selected_month_marker(pair, NULL, palette), 0)
  expect_length(selected_month_marker(pair, as.Date("1900-01-01"), palette), 0)
  expect_length(selected_month_marker(pair, chosen, palette), 2)

  expect_length(selected_month_line(NULL, palette, pair$date), 0)
  expect_length(selected_month_line(as.Date("1900-01-01"), palette, pair$date), 0)
  expect_length(selected_month_line(chosen, palette, pair$date), 1)
})

test_that("charts accept a selected month in both colour modes", {
  panel <- leading_panel(3)
  pair <- prepare_pair(panel, "x_series", "y_series")
  chosen <- pair$date[40]
  series <- series_long(panel, c("x_series", "y_series"), min(panel$date), max(panel$date))
  spells <- recession_spells(panel$date, panel$recession)
  labels <- c(x_series = "X", y_series = "Y")
  correlations <- correlation_over_time(pair, window = 24, start = 12)

  for (mode in c("light", "dark")) {
    plots <- list(
      plot_scatter(pair, "x", "y", mode = mode, selected_date = chosen),
      plot_connected_scatter(pair, "x", "y", smoothing = 3, mode = mode, selected_date = chosen),
      plot_time_series(series, spells, labels, mode = mode, selected_date = chosen),
      plot_standardized_series(standardize_series(series), spells, labels, mode = mode, selected_date = chosen),
      plot_correlation_over_time(correlations, 0.5, spells, "x", "y", mode = mode, selected_date = chosen)
    )
    for (plot in plots) expect_no_warning(ggplot2::ggplot_build(plot))
  }

  marked <- ggplot2::ggplot_build(plot_scatter(pair, "x", "y", selected_date = chosen))
  expect_true(any(vapply(marked$data, function(layer) nrow(layer) == 1, logical(1))))
})
