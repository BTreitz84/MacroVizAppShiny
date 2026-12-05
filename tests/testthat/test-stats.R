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

test_that("correlation_by_decade hides r for decades with too few months", {
  pair <- tibble(
    decade = factor(c(rep("1990", 15), rep("2000", 5))),
    x = c(1:15, 1:5),
    y = c(2 * (1:15), 1:5)
  )
  result <- correlation_by_decade(pair, min_obs = 12)
  expect_equal(result$n, c(15, 5))
  expect_equal(result$r[1], 1)
  expect_true(is.na(result$r[2]))
})
