test_that("parse_event_dates reads every date format found in the shock files", {
  parsed <- parse_event_dates(c("33424", "3/20/2019", "1991-01-08 11:30", "2019-06-19", "4-Feb-94", "04-Feb-1994", "27-Jan-00", "", "NA"))
  expect_equal(
    parsed,
    as.Date(c("1991-07-05", "2019-03-20", "1991-01-08", "2019-06-19", "1994-02-04", "1994-02-04", "2000-01-27", NA, NA))
  )
})

test_that("parse_event_dates reads six-digit year-month codes as the first of the month", {
  expect_equal(parse_event_dates(c("200409", "199001", "33424")), as.Date(c("2004-09-01", "1990-01-01", "1991-07-05")))
})

test_that("parse_shock_values treats the missing markers as NA", {
  expect_equal(parse_shock_values(c("1.5", "", "NA", "N/A", "#N/A", "-2E-2")), c(1.5, NA, NA, NA, NA, -0.02))
})

test_that("monthly_shocks sums events and fills only inside each series' own sample", {
  events <- tibble(
    series_id = c("a", "a", "a", "b"),
    date = as.Date(c("2000-01-10", "2000-01-25", "2000-04-03", "2000-03-15")),
    value = c(1, 2, 5, 7)
  )
  monthly <- monthly_shocks(events)
  a <- filter(monthly, series_id == "a")
  expect_equal(a$month, as.Date(c("2000-01-01", "2000-02-01", "2000-03-01", "2000-04-01")))
  expect_equal(a$value, c(3, 0, 0, 5))
  expect_equal(a$n_events, c(2L, 0L, 0L, 1L))
  expect_equal(filter(monthly, series_id == "b")$month, as.Date("2000-03-01"))
})

test_that("shock_column leaves months outside the sample missing", {
  monthly <- tibble(series_id = "a", month = as.Date(c("2000-02-01", "2000-03-01")), value = c(0, 4), n_events = c(0L, 1L))
  dates <- seq(as.Date("2000-01-01"), by = "month", length.out = 4)
  expect_equal(shock_column(monthly, "a", dates), c(NA, 0, 4, NA))
})

test_that("shock_index counts duplicate dates", {
  events <- tibble(series_id = "a", date = as.Date(c("2000-01-10", "2000-01-10", "2000-02-01")), value = c(1, 3, 5))
  index <- shock_index(events)
  expect_equal(index$n_events, 3)
  expect_equal(index$n_duplicate_dates, 1)
  expect_equal(index$mean, 3)
})

test_that("compare_months counts only months where both series exist", {
  ours <- tibble(month = as.Date(c("2000-01-01", "2000-02-01", "2000-03-01")), value = c(1, 2, 3))
  reference <- tibble(month = as.Date(c("2000-02-01", "2000-03-01", "2000-04-01")), value = c(2, 3.5, 9))
  result <- compare_months(ours, reference, "a", "ref")
  expect_equal(result$n_months_compared, 2)
  expect_equal(result$n_months_differ, 1)
  expect_equal(result$max_abs_difference, 0.5)
})

test_that("shock catalog rows and extraction specs line up", {
  catalog <- read_catalog()
  spec <- read_shock_spec()
  shock_rows <- filter(catalog, source == "shocks")
  expect_setequal(shock_rows$source_id, spec$series_id)
  expect_true(all(shock_rows$group == "Monetary policy shocks"))
  expect_true(all(shock_rows$native_frequency == "event"))
  expect_false(any(is.na(shock_rows$note)))
})

test_that("assemble_panel takes shock months from the monthly table", {
  catalog <- tibble(
    label = "Shock", source = "shocks", source_id = "s", native_frequency = "event",
    transform = "none", legacy_name = NA_character_
  )
  months <- seq(as.Date("2000-01-01"), by = "month", length.out = 4)
  fred_observations <- tibble(series_id = recession_series_id, date = months, value = 0)
  factor_returns <- tibble(source = "french", source_id = "x", date = months, value = 0)
  shock_months <- tibble(series_id = "s", month = months[2:3], value = c(0, 2), n_events = c(0L, 1L))
  panel <- assemble_panel(catalog, fred_observations, factor_returns, NULL, shock_months)
  expect_equal(filter(panel, date >= months[1])$Shock, c(NA, 0, 2, NA))
})
