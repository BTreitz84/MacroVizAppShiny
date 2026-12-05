safe_correlation <- function(x, y) {
  if (length(x) < 3 || sd(x) == 0 || sd(y) == 0) return(NA_real_)
  cor(x, y)
}

correlation_overall <- function(pair) {
  tibble(n = nrow(pair), r = safe_correlation(pair$x, pair$y))
}

correlation_by_decade <- function(pair, min_obs = 12) {
  pair |>
    group_by(decade) |>
    summarise(
      n = n(),
      r = if (n() >= min_obs) safe_correlation(x, y) else NA_real_,
      .groups = "drop"
    )
}
