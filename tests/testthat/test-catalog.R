test_that("the shipped catalog has unique labels and known units", {
  catalog <- read_catalog()
  expect_equal(anyDuplicated(catalog$label), 0)
  expect_true(all(catalog$unit %in% names(unit_labels)))
  expect_true(all(catalog$source %in% c("fred", "french", "aqr", "q_factors", "legacy", "shocks", "shadow", "robeco", "pastor", "yahoo", "fed_ebp")))
  expect_true(all(catalog$transform %in% c("none", "yoy_pct", "inverse_yoy_pct", "cumulative_change_12m")))
})

test_that("grouped_choices keeps the catalog order of groups", {
  catalog <- tibble(label = c("a", "b", "c"), group = c("G2", "G1", "G2"))
  choices <- grouped_choices(catalog)
  expect_equal(names(choices), c("G2", "G1"))
  expect_equal(choices$G2, c("a", "c"))
})

test_that("axis_label appends the lag and the unit", {
  catalog <- tibble(label = "Federal Funds Rate", unit = "level_pct")
  expect_equal(axis_label("Federal Funds Rate", 0, catalog), "Federal Funds Rate (level, %)")
  expect_equal(axis_label("Federal Funds Rate", 3, catalog), "Federal Funds Rate, lagged 3 months (level, %)")
})
