test_that("add_decade assigns the decade a month belongs to", {
  panel <- toy_panel()
  expect_equal(as.character(panel$decade), c("1990", "1990", "2000", "2000", "2000", "2000"))
})

test_that("prepare_pair lags x and drops months without both values", {
  pair <- prepare_pair(toy_panel(), "rising", "doubling", x_lag = 2)
  expect_equal(pair$x, c(1, 2, 3, 4))
  expect_equal(pair$y, c(6, 8, 10, 12))
})

test_that("prepare_pair applies the lag before the date window", {
  pair <- prepare_pair(toy_panel(), "rising", "doubling", x_lag = 1, start = as.Date("2000-01-01"))
  expect_equal(pair$date[1], as.Date("2000-01-01"))
  expect_equal(pair$x[1], 2)
})

test_that("prepare_pair keeps the date window inclusive", {
  pair <- prepare_pair(toy_panel(), "rising", "doubling",
                       start = as.Date("2000-01-01"), end = as.Date("2000-02-01"))
  expect_equal(nrow(pair), 2)
})

test_that("swap_selection exchanges variables and their lags", {
  swapped <- swap_selection("Rates", "Inflation", 3, 0)

  expect_equal(swapped$x_var, "Inflation")
  expect_equal(swapped$y_var, "Rates")
  expect_equal(swapped$x_lag, 0)
  expect_equal(swapped$y_lag, 3)
})

test_that("series_long returns one row per date and variable", {
  long <- series_long(toy_panel(), c("rising", "doubling"), as.Date("1999-11-01"), as.Date("2000-04-01"))
  expect_equal(nrow(long), 12)
  expect_setequal(long$variable, c("rising", "doubling"))
})

test_that("series_long keeps only months where every selected variable has a value", {
  panel <- toy_panel()
  panel$doubling[c(1, 6)] <- NA
  long <- series_long(panel, c("rising", "doubling"), min(panel$date), max(panel$date))
  expect_equal(nrow(long), 8)
  expect_equal(min(long$date), panel$date[2])
  expect_equal(max(long$date), panel$date[5])
})

test_that("recession_spells returns each run of recession months with its end month", {
  panel <- toy_panel()
  spells <- recession_spells(panel$date, panel$recession)
  expect_equal(spells$start, as.Date(c("1999-12-01", "2000-04-01")))
  expect_equal(spells$end, as.Date(c("2000-02-01", "2000-05-01")))
})

test_that("recession_spells treats missing flags as no recession", {
  dates <- seq(as.Date("2000-01-01"), by = "month", length.out = 3)
  spells <- recession_spells(dates, c(NA, TRUE, NA))
  expect_equal(nrow(spells), 1)
  expect_equal(spells$start, as.Date("2000-02-01"))
})
