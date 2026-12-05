correlation_methods <- c(
  "Pearson (linear)" = "pearson",
  "Spearman (rank)" = "spearman"
)

correlation_symbols <- c(pearson = "Pearson r", spearman = "Spearman rho")

correlation_symbol <- function(method) {
  unname(correlation_symbols[method])
}

safe_correlation <- function(x, y, method = "pearson") {
  if (length(x) < 3 || sd(x) == 0 || sd(y) == 0) return(NA_real_)
  cor(x, y, method = method)
}

correlation_overall <- function(pair, method = "pearson") {
  tibble(n = nrow(pair), r = safe_correlation(pair$x, pair$y, method))
}

summarise_pair <- function(pair, method = "pearson") {
  overall <- correlation_overall(pair, method)
  has_rows <- nrow(pair) > 0

  tibble(
    correlation = if (is.na(overall$r)) "n/a" else formatC(overall$r, format = "f", digits = 2),
    months = format(overall$n, big.mark = ","),
    period = if (has_rows) paste(format(min(pair$date), "%b %Y"), "to", format(max(pair$date), "%b %Y")) else "n/a"
  )
}

correlation_by_period <- function(pair, min_obs = 12, method = "pearson") {
  pair |>
    group_by(period) |>
    summarise(
      n = n(),
      r = if (n() >= min_obs) safe_correlation(x, y, method) else NA_real_,
      .groups = "drop"
    )
}
