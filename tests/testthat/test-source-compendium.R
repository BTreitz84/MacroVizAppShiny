test_that("match_reference returns the first matching row of the right source", {
  references <- tibble(
    source = c("shocks", "shocks", "fred"), key_pattern = c("^a_", NA, NA),
    provider = c("first", "second", "third")
  )
  expect_equal(match_reference("shocks", "a_x", references)$provider, "first")
  expect_equal(match_reference("shocks", "b_x", references)$provider, "second")
  expect_equal(nrow(match_reference("legacy", "z", references)), 0)
})

test_that("build_source_table has one row per catalog variable plus the recession flag", {
  catalog <- read_catalog()
  provenance <- tibble(
    series_id = c(filter(catalog, source == "fred")$source_id, recession_series_id),
    release = "r", provider = "p", provider_link = "l", title = "t", units = "u",
    frequency = "Monthly", seasonal_adjustment = "NSA", retrieved = Sys.Date()
  )
  table <- build_source_table(catalog, provenance, read_source_references())
  expect_equal(nrow(table), nrow(catalog) + 1)
  expect_equal(names(table), source_compendium_columns)
  expect_false(any(is.na(table$provider[table$source_type != "legacy"])))
  expect_true(all(table$origin_status %in% c("verified (FRED API)", table$origin_status)))
})

test_that("every citation key in the shipped table exists in the bibliography", {
  table <- build_source_table(
    read_catalog(),
    tibble(
      series_id = c(filter(read_catalog(), source == "fred")$source_id, recession_series_id),
      release = "r", provider = "p", provider_link = "l", title = "t", units = "u",
      frequency = "Monthly", seasonal_adjustment = "NSA", retrieved = Sys.Date()
    ),
    read_source_references()
  )
  expect_equal(nrow(check_bib_keys(table, project_path("docs", "references.bib"))), 0)
})

test_that("the shipped references file reads without parsing problems", {
  references <- read_source_references()
  expect_equal(nrow(readr::problems(references)), 0)
  expect_true(all(c("source", "key_pattern", "provider", "citation_keys", "origin_status") %in% names(references)))
})
