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

test_that("correlation_matrix agrees with cor(), is symmetric and has a unit diagonal", {
  panel <- relationship_panel()
  variables <- c("x_series", "noise_series", "opposite_series")
  result <- correlation_matrix(panel, variables, min(panel$date), max(panel$date))

  expect_equal(nrow(result), 9)
  expect_setequal(levels(result$variable_x), variables)
  pick <- function(a, b) result$r[result$variable_x == a & result$variable_y == b]
  expect_equal(pick("x_series", "noise_series"), cor(panel$x_series, panel$noise_series))
  expect_equal(pick("x_series", "noise_series"), pick("noise_series", "x_series"))
  expect_equal(pick("x_series", "x_series"), 1)
  expect_lt(pick("x_series", "opposite_series"), -0.9)
})

test_that("correlation_matrix blanks pairs with too few shared months and respects the window", {
  panel <- relationship_panel()
  result <- correlation_matrix(panel, c("x_series", "short_series"), min(panel$date), max(panel$date))
  expect_equal(nrow(result), 4)
  overlap_pair <- result[result$variable_x == "x_series" & result$variable_y == "short_series", ]
  expect_equal(overlap_pair$n, 40)
  expect_false(is.na(overlap_pair$r))

  early <- correlation_matrix(panel, c("x_series", "short_series"), min(panel$date), panel$date[100])
  expect_true(is.na(early$r[early$variable_x == "x_series" & early$variable_y == "short_series"]))
})

test_that("correlation_matrix uses ranks for spearman", {
  panel <- relationship_panel()
  panel$curve_series <- exp(panel$x_series / 2)
  result <- correlation_matrix(panel, c("x_series", "curve_series"), min(panel$date), max(panel$date), "spearman")
  expect_equal(result$r[result$variable_x == "x_series" & result$variable_y == "curve_series"], 1)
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
  matrix_long <- correlation_matrix(panel, c("x_series", "noise_series", "opposite_series", "y_series"), min(panel$date), max(panel$date))
  ranking <- rank_relationships(panel, relationship_catalog(), "x_series", min(panel$date), max(panel$date), best_lag = TRUE, max_lag = 6)

  for (mode in c("light", "dark")) {
    expect_s3_class(plot_correlation_heatmap(matrix_long, mode, "spearman"), "ggplot")
    expect_no_warning(ggplot2::ggplot_build(plot_correlation_heatmap(matrix_long, mode)))
    expect_s3_class(plot_relationship_ranking(ranking, "X", best_lag = TRUE, mode = mode), "ggplot")
    expect_s3_class(plot_relationship_ranking(mutate(ranking, lag = 0L), "X", mode = mode), "ggplot")
  }

  with_lag <- jsonlite::fromJSON(ranking_table(ranking, best_lag = TRUE)$x$tag$attribs$data)
  expect_true("Lag" %in% names(with_lag))
  expect_equal(with_lag$Variable[1], ranking$variable[which.max(abs(ranking$r))])
  without_lag <- jsonlite::fromJSON(ranking_table(ranking, best_lag = FALSE)$x$tag$attribs$data)
  expect_false("Lag" %in% names(without_lag))
})

test_that("many variables turn the cell numbers off", {
  set.seed(3)
  wide <- as_tibble(matrix(rnorm(60 * 24), ncol = 24, dimnames = list(NULL, paste0("v", 1:24))))
  wide$date <- seq(as.Date("2000-01-01"), by = "month", length.out = 60)
  result <- correlation_matrix(wide, paste0("v", 1:24), min(wide$date), max(wide$date))
  plot <- plot_correlation_heatmap(result)
  expect_false(any(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomText"), logical(1))))
})

test_that("heatmap and ranking exports have clear column names", {
  panel <- relationship_panel()
  matrix_long <- correlation_matrix(panel, c("x_series", "y_series"), min(panel$date), max(panel$date))
  ranking <- rank_relationships(panel, relationship_catalog(), "x_series", min(panel$date), max(panel$date))
  expect_equal(names(export_heatmap(matrix_long)), c("variable_x", "variable_y", "correlation", "n_months"))
  expect_equal(
    names(export_ranking(ranking, "x_series")),
    c("anchor", "variable", "group", "correlation", "n_months", "lag_months_anchor_leads")
  )
})

test_that("the heatmap draws only the lower triangle including the diagonal", {
  panel <- relationship_panel()
  variables <- c("x_series", "noise_series", "opposite_series", "y_series")
  result <- correlation_matrix(panel, variables, min(panel$date), max(panel$date))
  drawn <- ggplot2::ggplot_build(plot_correlation_heatmap(result))$data[[1]]
  expect_equal(nrow(drawn), length(variables) * (length(variables) + 1) / 2)
})
