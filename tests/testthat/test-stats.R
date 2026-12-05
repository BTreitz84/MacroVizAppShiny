test_that("summarise_pair formats the stat cards", {
  pair <- prepare_pair(toy_panel(), "rising", "doubling")
  summary <- summarise_pair(pair)

  expect_equal(summary$correlation, "1.00")
  expect_equal(summary$months, "6")
  expect_equal(summary$period, "Nov 1999 to Apr 2000")
})

test_that("summarise_pair shows n/a when there is nothing to summarise", {
  summary <- summarise_pair(prepare_pair(toy_panel(), "rising", "doubling", start = as.Date("2030-01-01")))

  expect_equal(summary$correlation, "n/a")
  expect_equal(summary$months, "0")
  expect_equal(summary$period, "n/a")
})

test_that("safe_correlation returns known values", {
  expect_equal(safe_correlation(1:10, 2 * (1:10)), 1)
  expect_equal(safe_correlation(1:10, -(1:10)), -1)
  expect_equal(safe_correlation(c(1, 2, 3, 4), c(2, 1, 4, 3)), 0.6)
})

test_that("safe_correlation is NA when it is undefined", {
  expect_true(is.na(safe_correlation(rep(1, 10), 1:10)))
  expect_true(is.na(safe_correlation(1:2, 1:2)))
})

test_that("correlation_overall reports sample size and r", {
  pair <- tibble(x = 1:10, y = 3 * (1:10) + 1)
  result <- correlation_overall(pair)
  expect_equal(result$n, 10)
  expect_equal(result$r, 1)
})

test_that("correlation_by_period hides r for periods with too few months", {
  pair <- tibble(
    period = factor(c(rep("1990", 15), rep("2000", 5))),
    x = c(1:15, 1:5),
    y = c(2 * (1:15), 1:5)
  )
  result <- correlation_by_period(pair, min_obs = 12)
  expect_equal(result$n, c(15, 5))
  expect_equal(result$r[1], 1)
  expect_true(is.na(result$r[2]))
})

test_that("spearman correlation uses ranks, so a monotone curve gives 1", {
  x <- 1:20
  y <- exp(x / 3)
  expect_lt(safe_correlation(x, y, "pearson"), 0.95)
  expect_equal(safe_correlation(x, y, "spearman"), 1)
})

test_that("method flows through the summary and by-period correlations", {
  pair <- tibble(date = as.Date("2000-01-01") + 0:19 * 31, x = 1:20, y = exp((1:20) / 3))
  expect_equal(summarise_pair(pair, "spearman")$correlation, "1.00")
  expect_false(summarise_pair(pair, "pearson")$correlation == "1.00")
  expect_equal(correlation_symbol("spearman"), "Spearman rho")
})
