test_that("shadow_column leaves months without a value missing", {
  shadow <- tibble(series_id = c("a", "a", "b"), date = as.Date(c("2000-02-01", "2000-03-01", "2000-01-01")), value = c(1.5, -0.5, 9))
  dates <- seq(as.Date("2000-01-01"), by = "month", length.out = 4)
  expect_equal(shadow_column(shadow, "a", dates), c(NA, 1.5, -0.5, NA))
})

test_that("shadow_index summarises each series", {
  shadow <- tibble(series_id = "a", date = as.Date(c("2000-01-01", "2000-02-01")), value = c(-1, 3))
  index <- shadow_index(shadow)
  expect_equal(index$n_months, 2)
  expect_equal(index$min, -1)
  expect_equal(index$max, 3)
  expect_equal(index$last_month, as.Date("2000-02-01"))
})

test_that("shadow catalog rows and extraction specs line up", {
  catalog <- read_catalog()
  spec <- read_shadow_spec()
  shadow_rows <- filter(catalog, source == "shadow")
  expect_setequal(shadow_rows$source_id, spec$series_id)
  expect_true(all(shadow_rows$group == "Shadow rates"))
  expect_true(all(shadow_rows$unit == "level_pct"))
})

test_that("assemble_panel takes shadow rates from the monthly table", {
  catalog <- tibble(
    label = "Shadow", source = "shadow", source_id = "s", native_frequency = "monthly",
    transform = "none", legacy_name = NA_character_
  )
  months <- seq(as.Date("2000-01-01"), by = "month", length.out = 4)
  fred_observations <- tibble(series_id = recession_series_id, date = months, value = 0)
  factor_returns <- tibble(source = "french", source_id = "x", date = months, value = 0)
  shadow <- tibble(series_id = "s", date = months[2:3], value = c(-1, 2))
  panel <- assemble_panel(catalog, fred_observations, factor_returns, NULL, shadow_rates = shadow)
  expect_equal(filter(panel, date >= months[1])$Shadow, c(NA, -1, 2, NA))
})
