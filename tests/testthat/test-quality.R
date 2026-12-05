quality_panel <- function() {
  months <- seq(as.Date("2000-01-01"), by = "month", length.out = 100)
  tibble(
    date = months,
    recession = FALSE,
    healthy = sin(seq_len(100)),
    empty = NA_real_,
    short = c(rep(NA_real_, 90), sin(1:10)),
    stale = c(sin(seq_len(60)), rep(NA_real_, 40)),
    spiky = c(rep(c(-1, 0, 1, 2), 24), 5000, 0, 1, 2)
  )
}

run_checks <- function(panel) {
  run_quality_checks(panel, min_obs = 20, max_stale_months = 12, extreme_value_threshold = 50)
}

test_that("summarise_coverage counts observations and first and last dates", {
  coverage <- summarise_coverage(quality_panel())
  stale <- filter(coverage, variable == "stale")
  expect_equal(stale$n_obs, 60)
  expect_equal(stale$first_obs, as.Date("2000-01-01"))
  expect_equal(stale$last_obs, as.Date("2004-12-01"))
  expect_equal(filter(coverage, variable == "empty")$n_obs, 0)
})

test_that("each quality check flags only the variable it should", {
  issues <- run_checks(quality_panel())
  flagged <- function(check_name) filter(issues, check == check_name)$variable
  expect_equal(flagged("empty_variable"), "empty")
  expect_equal(flagged("short_history"), "short")
  expect_setequal(flagged("stale_variable"), c("stale"))
  expect_equal(flagged("extreme_values"), "spiky")
})

test_that("a healthy panel produces no issues", {
  panel <- select(quality_panel(), date, recession, healthy)
  expect_equal(nrow(run_checks(panel)), 0)
})

test_that("assert_monthly_dates accepts a complete monthly sequence", {
  expect_no_error(assert_monthly_dates(toy_panel()))
})

test_that("assert_monthly_dates rejects a missing month", {
  expect_error(assert_monthly_dates(toy_panel()[-3, ]), "monthly")
})

test_that("assert_catalog_is_consistent accepts the shipped catalog", {
  expect_no_error(assert_catalog_is_consistent(read_catalog()))
})

test_that("assert_catalog_is_consistent rejects duplicate labels and missing source ids", {
  catalog <- tibble(label = c("A", "A"), source = "fred", source_id = c("X", "Y"), transform = "none")
  expect_error(assert_catalog_is_consistent(catalog), "unique")

  missing_id <- tibble(label = "A", source = "fred", source_id = NA_character_, transform = "none")
  expect_error(assert_catalog_is_consistent(missing_id), "source_id")
})

test_that("assert_legacy_names_exist names the missing workbook columns", {
  catalog <- tibble(label = c("A", "B"), source = "legacy", legacy_name = c("a", "b"))
  workbook <- tibble(DATE = as.Date("2000-01-01"), a = 1)
  expect_error(assert_legacy_names_exist(workbook, catalog), "b")
})

test_that("assert_sources_complete names raw series that were not downloaded", {
  catalog <- tibble(
    label = c("Rate", "Mkt"), source = c("fred", "french"),
    source_id = c("RATE", "Mkt-RF"), transform = "none"
  )
  fred_observations <- tibble(series_id = c("RATE", recession_series_id), date = as.Date("2000-01-01"), value = 1)
  factor_returns <- tibble(source = "aqr", source_id = "MKT", date = as.Date("2000-01-01"), value = 1)
  expect_error(assert_sources_complete(catalog, fred_observations, factor_returns), "french:Mkt-RF")
})
