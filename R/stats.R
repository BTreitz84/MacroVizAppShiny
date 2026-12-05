safe_correlation <- function(x, y) {
  if (length(x) < 3 || sd(x) == 0 || sd(y) == 0) return(NA_real_)
  cor(x, y)
}

correlation_overall <- function(pair) {
  tibble(n = nrow(pair), r = safe_correlation(pair$x, pair$y))
}

summarise_pair <- function(pair) {
  overall <- correlation_overall(pair)
  has_rows <- nrow(pair) > 0

  tibble(
    correlation = if (is.na(overall$r)) "n/a" else formatC(overall$r, format = "f", digits = 2),
    months = format(overall$n, big.mark = ","),
    period = if (has_rows) paste(format(min(pair$date), "%b %Y"), "to", format(max(pair$date), "%b %Y")) else "n/a"
  )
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
