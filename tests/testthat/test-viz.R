test_that("every decade of the panel has its own colour", {
  panel_decades <- as.character(seq(1920, 2020, by = 10))
  expect_true(all(panel_decades %in% names(decade_colours)))
  expect_equal(anyDuplicated(decade_colours), 0)
})

test_that("decade colours are clearly distinguishable", {
  lab <- grDevices::convertColor(t(grDevices::col2rgb(decade_colours)) / 255, from = "sRGB", to = "Lab")
  distances <- as.matrix(dist(lab))
  diag(distances) <- Inf
  expect_gt(min(distances), 25)
})

test_that("assert_decades_have_colours names the decade that has no colour", {
  expect_silent(assert_decades_have_colours(factor(c("1990", "2000"))))
  expect_error(assert_decades_have_colours(factor("2090")), "2090")
})
