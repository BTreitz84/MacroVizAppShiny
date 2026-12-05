rolling_pair <- function(n_months = 120) {
  set.seed(7)
  x <- rnorm(n_months)
  tibble(date = seq(as.Date("2000-01-01"), by = "month", length.out = n_months), x = x, y = 0.5 * x + rnorm(n_months))
}

test_that("rolling correlation matches cor() on the same window", {
  pair <- rolling_pair()
  result <- rolling_correlation(pair, window = 24)
  expect_equal(nrow(result), 120 - 24 + 1)
  expect_equal(result$date[1], pair$date[24])
  expect_equal(result$r[1], cor(pair$x[1:24], pair$y[1:24]))
  expect_equal(result$r[nrow(result)], cor(pair$x[97:120], pair$y[97:120]))
  expect_true(all(result$n == 24))
})

test_that("expanding correlation starts at the first window and uses all earlier months", {
  pair <- rolling_pair()
  result <- expanding_correlation(pair, start = 12)
  expect_equal(result$date[1], pair$date[12])
  expect_equal(result$n[1], 12)
  expect_equal(result$r[1], cor(pair$x[1:12], pair$y[1:12]))
  expect_equal(result$r[nrow(result)], cor(pair$x, pair$y))
  expect_equal(result$n[nrow(result)], 120)
})

test_that("spearman rolling correlation uses ranks inside the window", {
  pair <- rolling_pair()
  result <- rolling_correlation(pair, window = 36, method = "spearman")
  expect_equal(result$r[5], cor(pair$x[5:40], pair$y[5:40], method = "spearman"))
})

test_that("gaps in the data lower the window count and short windows return NA", {
  pair <- rolling_pair()[-c(10:20), ]
  result <- rolling_correlation(pair, window = 24)
  expect_equal(nrow(result), 120 - 24 + 1)
  expect_equal(result$n[1], 24 - 11)

  sparse <- rolling_pair()[-c(2:60), ]
  expect_true(all(is.na(rolling_correlation(sparse, window = 24)$r[1:10])))
})

test_that("series too short for the window give an empty result", {
  expect_equal(nrow(rolling_correlation(rolling_pair(10), window = 24)), 0)
  expect_equal(nrow(expanding_correlation(rolling_pair(10), start = 12)), 0)
})

test_that("correlation_over_time labels both series and honours the switches", {
  pair <- rolling_pair()
  both <- correlation_over_time(pair, window = 24, start = 12)
  expect_setequal(unique(both$series), c(rolling_label(24), expanding_label(12)))
  expect_equal(unique(correlation_over_time(pair, show_expanding = FALSE)$series), rolling_label(default_rolling_window))
  expect_equal(nrow(correlation_over_time(pair, show_rolling = FALSE, show_expanding = FALSE)), 0)
})

test_that("correlation charts build in both colour modes", {
  pair <- rolling_pair()
  correlations <- correlation_over_time(pair, window = 24, start = 12)
  spells <- tibble(start = as.Date("2003-01-01"), end = as.Date("2004-01-01"))
  series <- series_long(
    mutate(leading_panel(3), x_series = x_series, y_series = coalesce(y_series, 0)),
    c("x_series", "y_series"), as.Date("2000-01-01"), as.Date("2009-12-01")
  )

  for (mode in c("light", "dark")) {
    expect_s3_class(
      plot_correlation_over_time(correlations, 0.4, spells, "X", "Y", mode = mode, correlation_method = "spearman"),
      "ggplot"
    )
    expect_s3_class(
      plot_correlation_over_time(filter(correlations, startsWith(series, "Rolling")), NA_real_, spells, "X", "Y", mode = mode),
      "ggplot"
    )
    expect_s3_class(
      plot_standardized_series(standardize_series(series), spells, c(x_series = "X", y_series = "Y"), mode = mode),
      "ggplot"
    )
  }
})

test_that("standardize_series gives each variable mean 0 and sd 1", {
  series <- series_long(toy_panel(), c("rising", "doubling"), as.Date("1999-11-01"), as.Date("2000-04-01"))
  result <- standardize_series(series)
  by_variable <- result |> group_by(variable) |> summarise(m = mean(value), s = sd(value))
  expect_equal(by_variable$m, c(0, 0))
  expect_equal(by_variable$s, c(1, 1))
})
