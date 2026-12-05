test_that("slugify makes file-name-safe text", {
  expect_equal(slugify("Consumer Price Index (YoY, %)"), "consumer-price-index-yoy")
})

test_that("download_filename names the tab and both variables", {
  expect_equal(
    download_filename("Lead / lag", "Federal Funds Rate", "Consumer Price Index", "png"),
    "us-macro_lead-lag_federal-funds-rate_vs_consumer-price-index.png"
  )
  expect_equal(download_filename("Data", "a", "b", "csv"), "us-macro_variable-overview.csv")
})

test_that("export_pair names the value columns after the variables", {
  pair <- prepare_pair(toy_panel(), "rising", "doubling")
  exported <- export_pair(pair, "Rising (level)", "Doubling (level)")

  expect_equal(names(exported), c("date", "recession", "decade", "Rising (level)", "Doubling (level)"))
  expect_equal(exported[["Doubling (level)"]], pair$y)
  expect_type(exported$decade, "character")
})

test_that("export_pair keeps both columns when the same variable is on both axes", {
  pair <- prepare_pair(toy_panel(), "rising", "rising")
  exported <- export_pair(pair, "Rising", "Rising")

  expect_equal(ncol(exported), 5)
  expect_equal(anyDuplicated(names(exported)), 0)
})

test_that("export_series puts each variable in its own column", {
  series <- series_long(toy_panel(), c("rising", "doubling"), as.Date("1999-11-01"), as.Date("2000-04-01"))
  exported <- export_series(series)

  expect_equal(names(exported), c("date", "rising", "doubling"))
  expect_equal(nrow(exported), 6)
})

test_that("export_lag_scan uses descriptive column names", {
  scan <- tibble(lag = c(-1, 0, 1), n = 10L, r = c(0.1, 0.2, 0.3))

  expect_equal(names(export_lag_scan(scan)), c("lag_months_x_leads_y", "n_months", "correlation"))
})

test_that("with_source_note keeps an existing caption and adds the data credit", {
  plain <- ggplot2::ggplot(data.frame(x = 1, y = 1), ggplot2::aes(x, y))
  captioned <- plain + ggplot2::labs(caption = "x = recession month")

  expect_match(ggplot2::get_labs(with_source_note(plain))$caption, "FRED")
  expect_match(ggplot2::get_labs(with_source_note(captioned))$caption, "x = recession month\nData: FRED")
})

test_that("download_filename adds the view when one is given", {
  expect_equal(
    download_filename("Over time", "A", "B", "csv", view = "Correlation over time"),
    "us-macro_over-time-correlation-over-time_a_vs_b.csv"
  )
})

test_that("export_correlation_over_time names its columns", {
  correlations <- tibble(date = as.Date("2000-01-01"), series = "Rolling, 60 months", n = 60, r = 0.3)
  expect_equal(names(export_correlation_over_time(correlations)), c("date", "series", "n_months_in_window", "correlation"))
})
