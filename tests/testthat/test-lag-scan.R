test_that("lag_scan finds the lead when x moves three months before y", {
  scan <- lag_scan(leading_panel(3), "x_series", "y_series", max_lag = 6)

  expect_equal(scan$lag, -6:6)
  expect_equal(strongest_lag(scan)$lag, 3)
  expect_equal(strongest_lag(scan)$r, 1)
})

test_that("lag_scan reports a negative lag when y moves before x", {
  scan <- lag_scan(leading_panel(3), "y_series", "x_series", max_lag = 6)

  expect_equal(strongest_lag(scan)$lag, -3)
})

test_that("lag_scan leaves r empty when too few months overlap", {
  scan <- lag_scan(leading_panel(3, n_months = 120), "x_series", "y_series", max_lag = 6,
                   start = as.Date("2000-01-01"), end = as.Date("2000-06-01"))

  expect_true(all(is.na(scan$r)))
  expect_equal(nrow(strongest_lag(scan)), 0)
})

test_that("describe_lead says who leads whom", {
  expect_equal(describe_lead(6, "Rates", "Inflation"), "Rates leads Inflation by 6 months")
  expect_equal(describe_lead(-1, "Rates", "Inflation"), "Inflation leads Rates by 1 month")
  expect_equal(describe_lead(0, "Rates", "Inflation"), "Rates and Inflation move together, with no lead")
})
