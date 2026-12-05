test_that("every preset uses catalog variables and lags the sliders allow", {
  catalog <- read_catalog()
  expect_true(all(relationship_presets$x_var %in% catalog$label))
  expect_true(all(relationship_presets$y_var %in% catalog$label))
  expect_true(all(relationship_presets$x_lag >= 0 & relationship_presets$x_lag <= max_lag_months))
  expect_true(all(relationship_presets$y_lag >= 0 & relationship_presets$y_lag <= max_lag_months))
  expect_equal(anyDuplicated(relationship_presets$name), 0)
})

test_that("preset_selection returns one row, or none for the empty choice", {
  expect_equal(nrow(preset_selection(relationship_presets$name[2])), 1)
  expect_equal(nrow(preset_selection("")), 0)
  expect_equal(unname(preset_choices()[1]), "")
})

test_that("moving_average is trailing and smooth_path drops the warm-up months", {
  expect_equal(moving_average(1:5, 2), c(NA, 1.5, 2.5, 3.5, 4.5))

  pair <- prepare_pair(leading_panel(3), "x_series", "y_series")
  expect_equal(nrow(smooth_path(pair, 12)), nrow(pair) - 11)
  expect_equal(nrow(smooth_path(pair, 1)), nrow(pair))
  expect_equal(smooth_path(pair, 1)$year[1], 2000 + 3 / 12)
  expect_equal(nrow(smooth_path(pair, 500)), 0)
})

test_that("the connected scatter builds in both colour modes and labels its ends", {
  pair <- prepare_pair(leading_panel(3), "x_series", "y_series")
  for (mode in c("light", "dark")) {
    plot <- plot_connected_scatter(pair, "x", "y", smoothing = 6, mode = mode, correlation_method = "spearman")
    expect_s3_class(plot, "ggplot")
    expect_match(ggplot2::get_labs(plot)$subtitle, "6-month moving average")
    expect_match(ggplot2::get_labs(plot)$subtitle, "Spearman rho")
    expect_no_warning(ggplot2::ggplot_build(plot))
  }
  expect_match(ggplot2::get_labs(plot_connected_scatter(pair, "x", "y", smoothing = 1))$subtitle, "raw monthly")
})
