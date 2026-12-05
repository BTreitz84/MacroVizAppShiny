default_rolling_window <- 60
default_expanding_start <- 12
min_window_share <- 0.8
faded_until_months <- 36

rolling_label <- function(window) {
  paste0("Rolling, ", window, " months")
}

expanding_label <- function(start) {
  paste0("Expanding, from ", start, " months")
}

monthly_grid <- function(pair) {
  tibble(date = seq(min(pair$date), max(pair$date), by = "month")) |>
    left_join(select(pair, date, x, y), by = "date")
}

correlation_in_rows <- function(grid, rows, method, min_obs) {
  x <- grid$x[rows]
  y <- grid$y[rows]
  complete <- !is.na(x) & !is.na(y)
  n <- sum(complete)
  r <- if (n >= min_obs) safe_correlation(x[complete], y[complete], method) else NA_real_
  c(n = n, r = r)
}

rolling_correlation <- function(pair, window = default_rolling_window, method = "pearson") {
  grid <- monthly_grid(pair)
  min_obs <- ceiling(min_window_share * window)
  last_rows <- if (nrow(grid) >= window) window:nrow(grid) else integer()

  if (length(last_rows) == 0) {
    return(tibble(date = as.Date(character()), n = numeric(), r = numeric()))
  }

  results <- vapply(
    last_rows,
    function(last) correlation_in_rows(grid, (last - window + 1):last, method, min_obs),
    numeric(2)
  )
  tibble(date = grid$date[last_rows], n = results["n", ], r = results["r", ])
}

expanding_correlation <- function(pair, start = default_expanding_start, method = "pearson") {
  grid <- monthly_grid(pair)
  first_usable <- which(cumsum(!is.na(grid$x) & !is.na(grid$y)) >= start)

  if (length(first_usable) == 0) {
    return(tibble(date = as.Date(character()), n = numeric(), r = numeric()))
  }

  last_rows <- seq(first_usable[1], nrow(grid))
  results <- vapply(
    last_rows,
    function(last) correlation_in_rows(grid, seq_len(last), method, start),
    numeric(2)
  )
  tibble(date = grid$date[last_rows], n = results["n", ], r = results["r", ])
}

correlation_over_time <- function(pair, show_rolling = TRUE, window = default_rolling_window,
                                  show_expanding = TRUE, start = default_expanding_start,
                                  method = "pearson") {
  parts <- list()
  if (show_rolling) {
    parts$rolling <- mutate(rolling_correlation(pair, window, method), series = rolling_label(window))
  }
  if (show_expanding) {
    parts$expanding <- mutate(expanding_correlation(pair, start, method), series = expanding_label(start))
  }
  if (length(parts) == 0) {
    return(tibble(date = as.Date(character()), series = character(), n = numeric(), r = numeric()))
  }
  bind_rows(parts) |>
    filter(!is.na(r)) |>
    select(date, series, n, r)
}
