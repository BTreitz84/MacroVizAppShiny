test_that("freshness_note states the last month of data and the update date", {
  build <- tibble(sample_end = as.Date("2026-11-01"), data_vintage = as.Date("2026-12-04"))

  expect_equal(freshness_note(build), "Data through Nov 2026, last updated 4 Dec 2026.")
})

test_that("overview_table builds a searchable table with one row per variable", {
  overview <- tibble(
    Variable = c("a", "b"), Group = "G", Unit = "level, %", `Unit confirmed` = "yes",
    Observations = c(100L, 2000L), First = "1990-01", Last = "2020-12"
  )
  table <- overview_table(overview)

  expect_s3_class(table, "reactable")
  expect_true(table$x$tag$attribs$searchable)
  expect_equal(jsonlite::fromJSON(table$x$tag$attribs$data)$Variable, c("a", "b"))
})
