test_that("carry_forward fills gaps up to the allowed length only", {
  expect_equal(carry_forward(c(1, NA, NA, NA, 5), max_gap = 2), c(1, 1, 1, NA, 5))
})

test_that("carry_forward leaves leading gaps empty", {
  expect_equal(carry_forward(c(NA, 2, NA), max_gap = 2), c(NA, 2, 2))
})

test_that("apply_transform leaves values alone for 'none'", {
  expect_equal(apply_transform(c(1, 2, 3), "none"), c(1, 2, 3))
})

test_that("apply_transform computes year-over-year percent change", {
  values <- c(rep(100, 12), 110, 121)
  result <- apply_transform(values, "yoy_pct")
  expect_true(all(is.na(result[1:12])))
  expect_equal(result[13:14], c(10, 21))
})

test_that("apply_transform inverts the quote before the year-over-year change", {
  values <- c(rep(0.5, 12), 0.25, 1)
  result <- apply_transform(values, "inverse_yoy_pct")
  expect_true(all(is.na(result[1:12])))
  expect_equal(result[13:14], c(100, -50))
})

test_that("apply_transform rejects unknown transforms", {
  expect_error(apply_transform(1, "log"), "Unknown transform")
})

test_that("fred_column fills quarterly observations across their months", {
  dates <- seq(as.Date("2000-01-01"), by = "month", length.out = 8)
  observations <- tibble(
    series_id = "Q",
    date = as.Date(c("2000-01-01", "2000-04-01")),
    value = c(10, 20)
  )
  result <- fred_column(observations, "Q", "quarterly", "none", dates)
  expect_equal(result, c(10, 10, 10, 20, 20, 20, NA, NA))
})

test_that("assemble_panel combines fred, factor and legacy sources on one monthly grid", {
  catalog <- tibble(
    label = c("Rate", "Quarterly", "Mkt", "Old"),
    source = c("fred", "fred", "french", "legacy"),
    source_id = c("RATE", "Q", "Mkt-RF", NA),
    native_frequency = c("monthly", "quarterly", "monthly", NA),
    transform = "none",
    legacy_name = c(NA, NA, NA, "old_column")
  )
  months <- seq(as.Date("2000-01-01"), by = "month", length.out = 6)
  fred_observations <- bind_rows(
    tibble(series_id = "RATE", date = months, value = 1:6),
    tibble(series_id = "Q", date = as.Date("2000-01-01"), value = 7),
    tibble(series_id = recession_series_id, date = months, value = c(0, 1, 1, 0, 0, 0))
  )
  factor_returns <- tibble(source = "french", source_id = "Mkt-RF", date = months[2:3], value = c(0.5, -0.5))
  legacy_workbook <- tibble(DATE = months[1], old_column = 99)

  panel <- assemble_panel(catalog, fred_observations, factor_returns, legacy_workbook)

  expect_equal(panel$date[1], panel_start)
  expect_equal(names(panel), c("date", "recession", "Rate", "Quarterly", "Mkt", "Old"))
  panel <- filter(panel, date >= months[1])
  expect_equal(panel$date, months)
  expect_equal(panel$Rate, 1:6)
  expect_equal(panel$Quarterly, c(7, 7, 7, NA, NA, NA))
  expect_equal(panel$Mkt, c(NA, 0.5, -0.5, NA, NA, NA))
  expect_equal(panel$Old, c(99, NA, NA, NA, NA, NA))
  expect_equal(panel$recession, c(FALSE, TRUE, TRUE, FALSE, FALSE, FALSE))
})

test_that("assemble_panel computes year-over-year from history before the panel start", {
  catalog <- tibble(
    label = "Prices", source = "fred", source_id = "P",
    native_frequency = "monthly", transform = "yoy_pct", legacy_name = NA_character_
  )
  months <- seq(as.Date("1919-01-01"), as.Date("1920-02-01"), by = "month")
  fred_observations <- bind_rows(
    tibble(series_id = "P", date = months, value = c(rep(100, 12), 110, 121)),
    tibble(series_id = recession_series_id, date = months, value = 0)
  )
  factor_returns <- tibble(source = character(), source_id = character(), date = as.Date(character()), value = numeric())

  panel <- assemble_panel(catalog, fred_observations, factor_returns, NULL)

  expect_equal(panel$date[1], as.Date("1920-01-01"))
  expect_equal(panel$Prices, c(10, 21))
})
