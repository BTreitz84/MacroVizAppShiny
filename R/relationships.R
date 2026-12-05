max_heatmap_variables <- 30
heatmap_label_limit <- 20
heatmap_min_height_px <- 520
heatmap_row_px <- 26
heatmap_margin_px <- 260

heatmap_height_px <- function(n_variables) {
  max(heatmap_min_height_px, heatmap_row_px * n_variables + heatmap_margin_px)
}
min_overlap_for_matrix <- 24
min_overlap_for_ranking <- 60
ranking_top_n <- 15
ranking_max_n <- 30
ranking_all_groups <- "All groups"

cluster_order <- function(correlations) {
  if (ncol(correlations) < 3) return(colnames(correlations))
  distances <- 1 - correlations
  distances[is.na(distances)] <- 1
  diag(distances) <- 0
  tree <- hclust(as.dist((distances + t(distances)) / 2), method = "average")
  colnames(correlations)[tree$order]
}

correlation_matrix <- function(panel, variables, start, end, method = "pearson") {
  variables <- unique(variables)
  values <- as.matrix(panel[panel$date >= start & panel$date <= end, variables, drop = FALSE])
  correlations <- suppressWarnings(cor(values, use = "pairwise.complete.obs", method = method))
  overlap <- crossprod(!is.na(values) * 1)
  correlations[overlap < min_overlap_for_matrix] <- NA_real_
  ordered <- cluster_order(correlations)

  expand.grid(variable_x = ordered, variable_y = ordered, stringsAsFactors = FALSE) |>
    as_tibble() |>
    mutate(
      r = correlations[cbind(variable_x, variable_y)],
      n = overlap[cbind(variable_x, variable_y)],
      variable_x = factor(variable_x, levels = ordered),
      variable_y = factor(variable_y, levels = ordered)
    )
}

lagged_values <- function(values, months) {
  if (months == 0) return(values)
  c(rep(NA_real_, months), values[seq_len(length(values) - months)])
}

correlation_at_lag <- function(target_values, other_values, in_window, lag, method, min_obs) {
  x <- lagged_values(target_values, max(lag, 0))[in_window]
  y <- lagged_values(other_values, max(-lag, 0))[in_window]
  complete <- !is.na(x) & !is.na(y)
  n <- sum(complete)
  r <- if (n >= min_obs) safe_correlation(x[complete], y[complete], method) else NA_real_
  c(n = n, r = r)
}

best_correlation_for <- function(target_values, other_values, in_window, lags, method, min_obs) {
  results <- vapply(lags, function(lag) correlation_at_lag(target_values, other_values, in_window, lag, method, min_obs), numeric(2))
  if (all(is.na(results["r", ]))) {
    return(tibble(lag = NA_integer_, n = NA_real_, r = NA_real_))
  }
  best <- which.max(abs(results["r", ]))
  tibble(lag = lags[best], n = unname(results["n", best]), r = unname(results["r", best]))
}

rank_relationships <- function(panel, catalog, target, start, end, method = "pearson",
                               best_lag = FALSE, max_lag = max_scan_lag_months) {
  others <- setdiff(variable_columns(panel), target)
  in_window <- panel$date >= start & panel$date <= end
  lags <- if (best_lag) -max_lag:max_lag else 0L

  results <- lapply(others, function(other) {
    best_correlation_for(panel[[target]], panel[[other]], in_window, lags, method, min_overlap_for_ranking)
  })

  tibble(variable = others) |>
    bind_cols(bind_rows(results)) |>
    left_join(select(catalog, variable = label, group), by = "variable") |>
    filter(!is.na(r)) |>
    arrange(desc(r))
}

ranking_in_group <- function(ranking, group) {
  if (is.null(group) || group %in% c("", ranking_all_groups)) return(ranking)
  filter(ranking, group == !!group)
}

top_relationships <- function(ranking, top_n = ranking_top_n) {
  bind_rows(
    ranking |> filter(r > 0) |> slice_max(r, n = top_n, with_ties = FALSE),
    ranking |> filter(r < 0) |> slice_min(r, n = top_n, with_ties = FALSE)
  ) |>
    arrange(r)
}

anchored_variable_set <- function(ranking, anchor, k) {
  closest <- ranking |>
    arrange(desc(abs(r))) |>
    slice_head(n = k)
  unique(c(anchor, closest$variable))
}

lag_to_sliders <- function(lag, anchor_side = "X") {
  anchor_lead <- max(lag, 0)
  other_lead <- max(-lag, 0)
  if (anchor_side == "Y") {
    tibble(x_lag = other_lead, y_lag = anchor_lead)
  } else {
    tibble(x_lag = anchor_lead, y_lag = other_lead)
  }
}
