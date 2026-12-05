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
