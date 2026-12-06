relationship_panel <- function() {
  set.seed(11)
  panel <- leading_panel(3, n_months = 240)
  panel$noise_series <- rnorm(240)
  panel$short_series <- c(rep(NA_real_, 200), rnorm(40))
  panel$opposite_series <- -panel$x_series + rnorm(240, sd = 0.2)
  panel
}

relationship_catalog <- function() {
  tibble(
    label = c("x_series", "y_series", "noise_series", "short_series", "opposite_series"),
    group = c("A", "A", "B", "B", "C")
  )
}

test_that("anchor_correlations agrees with cor(), excludes the anchor and sorts from positive to negative", {
  panel <- relationship_panel()
  variables <- c("x_series", "noise_series", "opposite_series", "y_series")
  result <- anchor_correlations(panel, variables, "x_series", min(panel$date), max(panel$date))

  expect_equal(nrow(result), 3)
  expect_false("x_series" %in% result$variable)
  expect_equal(result$r[result$variable == "noise_series"], cor(panel$x_series, panel$noise_series))
  expect_equal(result$r, sort(result$r, decreasing = TRUE))
  expect_lt(result$r[result$variable == "opposite_series"], -0.9)
  expect_equal(result$variable[nrow(result)], "opposite_series")
})

test_that("anchor_correlations blanks pairs with too few shared months, puts them last and respects the window", {
  panel <- relationship_panel()
  result <- anchor_correlations(panel, c("x_series", "short_series", "noise_series"), "x_series", min(panel$date), max(panel$date))
  expect_equal(result$n[result$variable == "short_series"], 40)
  expect_false(is.na(result$r[result$variable == "short_series"]))

  early <- anchor_correlations(panel, c("x_series", "short_series", "noise_series"), "x_series", min(panel$date), panel$date[100])
  expect_true(is.na(early$r[early$variable == "short_series"]))
  expect_equal(early$variable[nrow(early)], "short_series")
})

test_that("anchor_correlations uses ranks for spearman and works with the Y variable as anchor", {
  panel <- relationship_panel()
  panel$curve_series <- exp(panel$x_series / 2)
  result <- anchor_correlations(panel, c("x_series", "curve_series"), "x_series", min(panel$date), max(panel$date), "spearman")
  expect_equal(result$r, 1)
  from_y <- anchor_correlations(panel, c("x_series", "y_series"), "y_series", min(panel$date), max(panel$date))
  expect_equal(from_y$variable, "x_series")
})

test_that("rank_relationships at lag 0 matches cor() and drops short overlaps", {
  panel <- relationship_panel()
  ranking <- rank_relationships(panel, relationship_catalog(), "x_series", min(panel$date), max(panel$date))

  expect_false("x_series" %in% ranking$variable)
  expect_false("short_series" %in% ranking$variable)
  expect_equal(ranking$r[ranking$variable == "noise_series"], cor(panel$x_series, panel$noise_series))
  expect_equal(ranking$variable[1], "y_series")
  expect_equal(ranking$group[ranking$variable == "noise_series"], "B")
  expect_true(all(ranking$lag == 0))
})

test_that("rank_relationships best lag finds the lead and agrees with lag_scan", {
  panel <- relationship_panel()
  ranking <- rank_relationships(
    panel, relationship_catalog(), "x_series", min(panel$date), max(panel$date), best_lag = TRUE, max_lag = 6
  )
  y_row <- ranking[ranking$variable == "y_series", ]
  expect_equal(y_row$lag, 3)

  scan <- lag_scan(panel, "x_series", "y_series", max_lag = 6)
  peak <- strongest_lag(scan)
  expect_equal(y_row$lag, peak$lag)
  expect_equal(y_row$r, peak$r)

  reversed <- rank_relationships(
    panel, relationship_catalog(), "y_series", min(panel$date), max(panel$date), best_lag = TRUE, max_lag = 6
  )
  expect_equal(reversed$lag[reversed$variable == "x_series"], -3)
})

test_that("top_relationships keeps the strongest of each sign, sorted", {
  ranking <- tibble(variable = letters[1:6], r = c(0.9, 0.5, 0.1, -0.2, -0.6, -0.95), lag = 0L, n = 100, group = "g")
  top <- top_relationships(ranking, top_n = 2)
  expect_equal(top$variable, c("f", "e", "b", "a"))
  expect_equal(top$r, sort(top$r))
})

test_that("ranking_in_group keeps one group, or everything for the all-groups choice", {
  ranking <- tibble(variable = letters[1:4], r = c(0.9, 0.5, -0.2, -0.6), lag = 0L, n = 100, group = c("g1", "g2", "g1", "g2"))
  expect_equal(ranking_in_group(ranking, "g1")$variable, c("a", "c"))
  expect_equal(ranking_in_group(ranking, ranking_all_groups), ranking)
  expect_equal(ranking_in_group(ranking, ""), ranking)
  expect_equal(nrow(ranking_in_group(ranking, "missing")), 0)
})

test_that("the ranking chart honours top n and group", {
  ranking <- tibble(variable = letters[1:6], r = c(0.9, 0.5, 0.1, -0.2, -0.6, -0.95), lag = 0L, n = 100, group = "g")
  chart <- plot_relationship_ranking(ranking, "X", top_n = 1, group = "g")
  expect_equal(nrow(chart$data), 2)
  expect_match(chart$labels$subtitle, "top 1")
  expect_match(chart$labels$subtitle, "Group: g")
})

test_that("lag_to_sliders puts a positive lead on X and a negative one on Y", {
  expect_equal(lag_to_sliders(5), tibble(x_lag = 5, y_lag = 0))
  expect_equal(lag_to_sliders(-4), tibble(x_lag = 0, y_lag = 4))
  expect_equal(lag_to_sliders(0), tibble(x_lag = 0, y_lag = 0))
})

test_that("lag_to_sliders swaps the roles when the anchor is Y", {
  expect_equal(lag_to_sliders(5, "Y"), tibble(x_lag = 0, y_lag = 5))
  expect_equal(lag_to_sliders(-4, "Y"), tibble(x_lag = 4, y_lag = 0))
  expect_equal(lag_to_sliders(5, "X"), lag_to_sliders(5))
})

test_that("anchored_variable_set is the anchor plus the k strongest correlations of either sign", {
  ranking <- tibble(variable = letters[1:6], r = c(0.9, 0.5, 0.1, -0.2, -0.6, -0.95), lag = 0L, n = 100, group = "g")
  expect_equal(anchored_variable_set(ranking, "anchor", 3), c("anchor", "f", "a", "e"))
  expect_equal(anchored_variable_set(ranking, "anchor", 100), c("anchor", "f", "a", "e", "b", "d", "c"))
  expect_equal(anchored_variable_set(ranking[0, ], "anchor", 5), "anchor")
})

test_that("relationship charts and the ranking table build", {
  panel <- relationship_panel()
  anchored <- anchor_correlations(panel, c("x_series", "noise_series", "opposite_series", "y_series"), "x_series", min(panel$date), max(panel$date))
  ranking <- rank_relationships(panel, relationship_catalog(), "x_series", min(panel$date), max(panel$date), best_lag = TRUE, max_lag = 6)

  for (mode in c("light", "dark")) {
    expect_s3_class(plot_correlation_heatmap(anchored, "x_series", "Y", mode, "spearman"), "ggplot")
    expect_no_warning(ggplot2::ggplot_build(plot_correlation_heatmap(anchored, "x_series", "X", mode)))
    expect_s3_class(plot_relationship_ranking(ranking, "X", best_lag = TRUE, mode = mode), "ggplot")
    expect_s3_class(plot_relationship_ranking(mutate(ranking, lag = 0L), "X", mode = mode), "ggplot")
  }

  with_lag <- jsonlite::fromJSON(ranking_table(ranking, best_lag = TRUE)$x$tag$attribs$data)
  expect_true("Lag" %in% names(with_lag))
  expect_equal(with_lag$Variable[1], ranking$variable[which.max(abs(ranking$r))])
  without_lag <- jsonlite::fromJSON(ranking_table(ranking, best_lag = FALSE)$x$tag$attribs$data)
  expect_false("Lag" %in% names(without_lag))
})

test_that("the heatmap always names the compared variable and shows one tile per other variable", {
  panel <- relationship_panel()
  anchored <- anchor_correlations(panel, c("x_series", "noise_series", "opposite_series", "y_series"), "x_series", min(panel$date), max(panel$date))
  for (side in c("X", "Y")) {
    chart <- plot_correlation_heatmap(anchored, "x_series", side)
    drawn <- ggplot2::ggplot_build(chart)$data[[1]]
    expect_equal(nrow(drawn), 3)
    expect_match(chart$labels$title, "x_series")
    expect_equal(unique(as.character(chart$data$anchor_name)), paste0("x_series (", side, " variable)"))
  }
  chart <- plot_correlation_heatmap(anchored, "x_series")
  expect_equal(levels(chart$data$variable), rev(anchored$variable))
})

test_that("heatmap and ranking exports have clear column names", {
  panel <- relationship_panel()
  anchored <- anchor_correlations(panel, c("x_series", "y_series"), "x_series", min(panel$date), max(panel$date))
  ranking <- rank_relationships(panel, relationship_catalog(), "x_series", min(panel$date), max(panel$date))
  expect_equal(names(export_heatmap(anchored, "x_series")), c("anchor", "variable", "correlation", "n_months"))
  expect_equal(
    names(export_ranking(ranking, "x_series")),
    c("anchor", "variable", "group", "correlation", "n_months", "lag_months_anchor_leads")
  )
})
