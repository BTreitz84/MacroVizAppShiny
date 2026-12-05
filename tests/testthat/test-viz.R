relative_luminance <- function(hex) {
  channel <- grDevices::col2rgb(hex) / 255
  linear <- ifelse(channel <= 0.03928, channel / 12.92, ((channel + 0.055) / 1.055)^2.4)
  colSums(linear * c(0.2126, 0.7152, 0.0722))
}

contrast_against <- function(hex, background) {
  lighter <- pmax(relative_luminance(hex), relative_luminance(background))
  darker <- pmin(relative_luminance(hex), relative_luminance(background))
  (lighter + 0.05) / (darker + 0.05)
}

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

test_that("decade colours stay visible on the light and the dark page background", {
  expect_true(all(contrast_against(decade_colours, "#FFFFFF") > 2))
  expect_true(all(contrast_against(decade_colours, "#212529") > 2))
})

test_that("assert_decades_have_colours names the decade that has no colour", {
  expect_silent(assert_decades_have_colours(factor(c("1990", "2000"))))
  expect_error(assert_decades_have_colours(factor("2090")), "2090")
})

test_that("plot_palette knows light and dark and rejects anything else", {
  expect_named(plot_palette("light"), names(plot_palette("dark")))
  expect_error(plot_palette("sepia"), "Unknown colour mode")
})

test_that("highlighting a decade without data in the window builds a plain scatter", {
  pair <- prepare_pair(toy_panel(), "rising", "doubling")
  expect_no_warning(ggplot2::ggplot_build(plot_scatter(pair, "x", "y", highlight_decades = "1970")))
})

test_that("plot_lag_scan builds in both colour modes and names the strongest lag", {
  scan <- lag_scan(leading_panel(3), "x_series", "y_series", max_lag = 6)

  for (mode in c("light", "dark")) {
    plot <- plot_lag_scan(scan, "X", "Y", mode = mode)
    expect_s3_class(plot, "ggplot")
    expect_match(ggplot2::get_labs(plot)$subtitle, "X leads Y by 3 months")
  }
})

test_that("every chart builds in both colour modes", {
  pair <- prepare_pair(toy_panel(), "rising", "doubling")
  series <- series_long(toy_panel(), c("rising", "doubling"), min(toy_panel()$date), max(toy_panel()$date))
  spells <- recession_spells(toy_panel()$date, toy_panel()$recession)
  labels <- c(rising = "Rising", doubling = "Doubling")

  for (mode in c("light", "dark")) {
    expect_s3_class(plot_scatter(pair, "x", "y", highlight_decades = "1990", mode = mode), "ggplot")
    expect_s3_class(plot_time_series(series, spells, labels, mode = mode), "ggplot")
    expect_s3_class(plot_by_decade(pair, "x", "y", mode = mode), "ggplot")
  }
})

test_that("the recession split labels each month and builds in both colour modes", {
  pair <- prepare_pair(toy_panel(), "rising", "doubling")
  for (mode in c("light", "dark")) {
    plot <- plot_by_recession(pair, "x", "y", mode = mode)
    expect_s3_class(plot, "ggplot")
    expect_no_warning(ggplot2::ggplot_build(plot))
  }
  periods <- plot_by_recession(pair, "x", "y")$data$period
  expect_equal(levels(periods), recession_states)
  expect_equal(sum(periods == "Recession"), sum(pair$recession))
})
