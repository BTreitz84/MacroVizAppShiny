test_that("cumulative_change is the 12-month change in the compounded value of one dollar", {
  returns <- rep(10, 14)
  result <- cumulative_change(returns / 100, 12)
  index <- 1.1^(1:14)
  expect_equal(result[1:12], index[1:12] - 1)
  expect_equal(result[13:14], index[13:14] - index[1:2])
})

test_that("cumulative_change starts at the first observation and stops at the last", {
  returns <- c(NA, NA, 0.1, 0.1, NA)
  result <- cumulative_change(returns, 12)
  expect_true(all(is.na(result[1:2])))
  expect_equal(result[3:4], c(0.1, 0.21))
  expect_true(is.na(result[5]))
  expect_equal(cumulative_change(rep(NA_real_, 3), 12), rep(NA_real_, 3))
})

test_that("apply_transform scales percent returns before cumulating", {
  expect_equal(apply_transform(c(10, 10), "cumulative_change_12m"), c(0.1, 0.21))
})

test_that("parse_robeco_rows reads the VOL and CMS columns as percent per month", {
  rows <- tibble(
    a = c("title", NA, "10624", "10652", "Avg (simple)"),
    b = c(NA, "VOL", "0.02", "-0.01", "x"),
    c = c(NA, "CMS", "0.03", "0.04", "y")
  )
  result <- parse_robeco_rows(rows)
  expect_setequal(result$source_id, c("VOL", "CMS"))
  expect_equal(filter(result, source_id == "VOL")$value, c(2, -1))
  expect_equal(filter(result, source_id == "CMS")$date, as.Date(c("1929-01-01", "1929-02-01")))
})

test_that("parse_pastor_lines keeps the traded factor and drops the missing code", {
  lines <- c(
    "% LIQUIDITY FACTORS", "% Month Agg Liq. Innov Liq (eq8) Traded Liq (LIQ_V)",
    "196801\t -0.01\t 0.02\t-99", "196802\t 0.03\t 0.01\t0.05", "196803\t 0.00\t 0.00\t-0.02"
  )
  result <- parse_pastor_lines(lines)
  expect_equal(result$date, as.Date(c("1968-02-01", "1968-03-01")))
  expect_equal(result$value, c(5, -2))
  expect_equal(unique(result$source), "pastor")
})

test_that("parse_yahoo_chart averages daily closes within complete months only", {
  stamp <- function(day) as.integer(as.numeric(as.POSIXct(day, tz = "UTC")))
  chart <- list(chart = list(result = list(list(
    timestamp = c(stamp("2026-10-01"), stamp("2026-10-02"), stamp("2026-11-03"), stamp("2026-12-01")),
    indicators = list(quote = list(list(close = c(100, 110, 120, 130))))
  ))))
  json <- jsonlite::toJSON(chart, auto_unbox = TRUE)
  result <- parse_yahoo_chart(as.character(json), "SP500", as.Date("2026-11-30"))
  expect_equal(result$date, as.Date(c("2026-10-01", "2026-11-01")))
  expect_equal(result$value, c(105, 120))
})

test_that("assemble_panel applies the transform to factor sources", {
  catalog <- tibble(
    label = "Level", source = "yahoo", source_id = "SP", native_frequency = "daily",
    transform = "yoy_pct", legacy_name = NA_character_
  )
  months <- seq(as.Date("2000-01-01"), by = "month", length.out = 14)
  fred_observations <- tibble(series_id = recession_series_id, date = months, value = 0)
  factor_returns <- tibble(source = "yahoo", source_id = "SP", date = months, value = c(rep(100, 12), 110, 121))
  panel <- assemble_panel(catalog, fred_observations, factor_returns, NULL)
  expect_equal(filter(panel, date >= months[1])$Level[13:14], c(10, 21))
})

test_that("parse_fed_ebp_lines returns the GZ spread and the excess bond premium as monthly series", {
  lines <- c(
    "date,gz_spread,ebp,est_prob",
    "1973-01-01,1.13,-0.05,0.18",
    "1973-02-01,1.08,NA,0.17"
  )
  result <- parse_fed_ebp_lines(lines)
  expect_setequal(result$source_id, c("gz_spread", "ebp"))
  expect_equal(unique(result$source), "fed_ebp")
  expect_equal(filter(result, source_id == "gz_spread")$value, c(1.13, 1.08))
  expect_equal(filter(result, source_id == "ebp")$date, as.Date("1973-01-01"))
})
