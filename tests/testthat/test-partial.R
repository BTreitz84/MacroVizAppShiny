common_driver_panel <- function(n_months = 240) {
  set.seed(11)
  driver <- as.numeric(arima.sim(list(ar = 0.8), n = n_months))
  tibble(
    date = seq(as.Date("1990-01-01"), by = "month", length.out = n_months),
    recession = FALSE,
    driver = driver,
    x_series = driver + rnorm(n_months, sd = 0.5),
    y_series = driver + rnorm(n_months, sd = 0.5)
  ) |>
    add_decade()
}

test_that("prepare_pair without a control keeps its columns", {
  pair <- prepare_pair(common_driver_panel(), "x_series", "y_series")
  expect_equal(names(pair), c("date", "decade", "recession", "x", "y"))
})

test_that("a control gives the textbook partial correlation", {
  panel <- common_driver_panel()
  raw <- prepare_pair(panel, "x_series", "y_series")
  partial <- prepare_pair(panel, "x_series", "y_series", control = "driver")

  r_xy <- cor(panel$x_series, panel$y_series)
  r_xz <- cor(panel$x_series, panel$driver)
  r_yz <- cor(panel$y_series, panel$driver)
  expected <- (r_xy - r_xz * r_yz) / sqrt((1 - r_xz^2) * (1 - r_yz^2))

  expect_equal(names(partial), names(raw))
  expect_equal(cor(partial$x, partial$y), expected)
  expect_gt(cor(raw$x, raw$y), 0.8)
  expect_lt(abs(cor(partial$x, partial$y)), 0.2)
})

test_that("a control only keeps months where all three series exist and respects the window", {
  panel <- common_driver_panel()
  panel$driver[1:12] <- NA
  partial <- prepare_pair(panel, "x_series", "y_series", control = "driver", start = as.Date("1990-06-01"))
  expect_equal(min(partial$date), as.Date("1991-01-01"))
})

test_that("lag_scan accepts a control and removes the shared driver at every lag", {
  panel <- common_driver_panel()
  raw_scan <- lag_scan(panel, "x_series", "y_series", max_lag = 3)
  partial_scan <- lag_scan(panel, "x_series", "y_series", max_lag = 3, control = "driver")
  expect_equal(partial_scan$lag, raw_scan$lag)
  expect_true(all(abs(partial_scan$r) < abs(raw_scan$r)))
})

test_that("too few months leave an empty pair instead of an error", {
  panel <- common_driver_panel()
  tiny <- prepare_pair(panel, "x_series", "y_series", control = "driver", start = as.Date("2009-11-01"))
  expect_equal(nrow(tiny), 0)
  expect_equal(names(tiny), c("date", "decade", "recession", "x", "y"))
})

test_that("labels say when a control is applied", {
  expect_equal(net_of_label("Rates", NULL), "Rates")
  expect_equal(net_of_label("Rates", "Oil"), "Rates, net of Oil")
  expect_equal(partial_symbol("pearson", NULL), "Pearson r")
  expect_equal(partial_symbol("spearman", "Oil"), "Partial Spearman rho")
})
