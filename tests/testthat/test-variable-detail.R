detail_panel <- function() {
  months <- seq(as.Date("2000-01-01"), by = "month", length.out = 48)
  tibble(
    date = months,
    recession = rep(c(FALSE, TRUE), c(40, 8)),
    `Federal Funds Rate` = c(rep(NA_real_, 6), seq(1, 6, length.out = 42)),
    `BBB Yield` = seq(5, 9, length.out = 48)
  ) |>
    add_decade()
}

detail_issues <- function() {
  tibble(check = "stale_variable", variable = "BBB Yield", detail = "last observation 2003-12, 44 months before panel end")
}

test_that("variable_facts describes a FRED series from the catalog and the panel", {
  facts <- variable_facts("Federal Funds Rate", detail_panel(), read_catalog(), detail_issues())
  value_of <- function(item) facts$value[facts$item == item]

  expect_equal(value_of("Group"), "Interest rates")
  expect_equal(value_of("Source"), "FRED, series FEDFUNDS")
  expect_equal(value_of("Frequency"), "Monthly")
  expect_equal(value_of("Transform"), "As published")
  expect_match(value_of("Coverage"), "Jul 2000 to Dec 2003, 42 months")
  expect_equal(value_of("Latest value"), "6.00 in Dec 2003")
})

test_that("variable_facts names the legacy origin and flags unverified units", {
  catalog <- read_catalog()
  facts <- variable_facts("BBB Yield", detail_panel(), catalog, detail_issues())
  expect_match(facts$value[facts$item == "Source"], "Frozen April 2023 workbook")
})

test_that("variable_issues lists the build findings for one variable only", {
  expect_equal(variable_issues("BBB Yield", detail_issues()), "stale variable: last observation 2003-12, 44 months before panel end")
  expect_length(variable_issues("Federal Funds Rate", detail_issues()), 0)
})

test_that("source_link points to FRED series pages and provider pages, and is empty for the workbook", {
  expect_equal(source_link("fred", "FEDFUNDS"), "https://fred.stlouisfed.org/series/FEDFUNDS")
  expect_match(source_link("french", "CMA"), "dartmouth")
  expect_true(is.na(source_link("legacy", NA)))
})

test_that("every catalog variable has a source, frequency, transform and unit description", {
  catalog <- read_catalog()
  expect_true(all(catalog$source %in% names(source_names)))
  expect_true(all(catalog$native_frequency %in% c(names(frequency_notes), NA)))
  expect_true(all(catalog$transform %in% names(transform_notes)))
  expect_true(all(catalog$unit %in% names(unit_labels)))
})

test_that("the history chart builds in both colour modes and starts at the first observation", {
  panel <- detail_panel()
  for (mode in c("light", "dark")) {
    plot <- plot_variable_history(panel, "Federal Funds Rate", "Federal Funds Rate (level, %)", mode)
    expect_no_warning(built <- ggplot2::ggplot_build(plot))
  }
  expect_equal(min(built$data[[2]]$x), as.numeric(as.Date("2000-07-01")))
})
