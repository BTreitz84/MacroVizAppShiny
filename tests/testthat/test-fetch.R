test_that("collect_fetches keeps successes and records failures", {
  fetch_one <- function(id) if (id == "bad") stop("no such series") else tibble(id = id, value = 1)
  result <- collect_fetches(c("a", "bad", "b"), fetch_one)

  expect_equal(result$data$id, c("a", "b"))
  expect_equal(result$failures$id, "bad")
  expect_match(result$failures$error, "no such series")
})

test_that("collect_fetches returns an empty failure table when everything works", {
  result <- collect_fetches("a", function(id) tibble(id = id))
  expect_equal(names(result$failures), c("id", "error"))
  expect_equal(nrow(result$failures), 0)
})

test_that("last_complete_month_end is the last day of the previous month", {
  expect_equal(last_complete_month_end(as.Date("2026-12-04")), as.Date("2026-11-30"))
  expect_equal(last_complete_month_end(as.Date("2027-01-01")), as.Date("2026-12-31"))
})

test_that("fred_requests lists each series once and always includes the recession flag", {
  catalog <- tibble(
    source = c("fred", "fred", "french"),
    source_id = c("A", "A", "Mkt-RF"),
    native_frequency = c("monthly", "monthly", "monthly")
  )
  requests <- fred_requests(catalog)
  expect_setequal(requests$series_id, c("A", recession_series_id))
})

test_that("read_fred_api_key prefers the environment variable", {
  withr::local_envvar(FRED_API_KEY = "abc123")
  expect_equal(read_fred_api_key(), "abc123")
})

test_that("parse_french_lines reads the monthly block and drops missing codes", {
  lines <- c(
    "This file was created using the CRSP database.",
    "",
    ",Mkt-RF,SMB,RF",
    "196307,   -0.39,   -0.48,    0.27",
    "196308,    5.08,  -99.99,    0.25",
    "",
    " Annual Factors: January-December ",
    ",Mkt-RF,SMB,RF",
    "1964,  10.00,  2.00,  3.00"
  )
  result <- parse_french_lines(lines)

  expect_equal(nrow(result), 5)
  expect_equal(unique(result$date), as.Date(c("1963-07-01", "1963-08-01")))
  expect_equal(result$value[result$source_id == "Mkt-RF"], c(-0.39, 5.08))
  expect_false("SMB" %in% result$source_id[result$date == as.Date("1963-08-01")])
})

test_that("parse_excel_dates handles text dates and Excel serial numbers", {
  expect_equal(
    parse_excel_dates(c("07/31/1926", "31078", NA)),
    as.Date(c("1926-07-31", "1985-01-31", NA))
  )
})

test_that("parse_aqr_rows picks the requested column and converts to percent", {
  rows <- tibble(
    a = c("notes", "DATE", "07/31/1926", "08/31/1926"),
    b = c(NA, "USA", "0.01", NA),
    c = c(NA, "AUS", "0.50", "0.60")
  )
  result <- parse_aqr_rows(rows, "USA", "MKT")

  expect_equal(result$date, as.Date("1926-07-01"))
  expect_equal(result$value, 1)
  expect_equal(result$source_id, "MKT")
})

test_that("parse_aqr_rows finds a header that is not in the first column", {
  rows <- tibble(
    a = c("notes", NA, "31078", "31106"),
    b = c(NA, "TSMOM", "0.04", "-0.02")
  )
  result <- parse_aqr_rows(rows, "TSMOM", "TSMOM")

  expect_equal(result$date, as.Date(c("1985-01-01", "1985-02-01")))
  expect_equal(result$value, c(4, -2))
})

test_that("parse_q_factors_lines returns one row per factor and month", {
  lines <- c("year,month,R_F,R_MKT", "1967,1,0.39,8.19", "1967,2,0.37,0.75")
  result <- parse_q_factors_lines(lines)

  expect_equal(nrow(result), 4)
  expect_setequal(result$source_id, c("R_F", "R_MKT"))
  expect_equal(max(result$date), as.Date("1967-02-01"))
})
