here::i_am("tests/testthat/helper-load-code.R")
invisible(lapply(list.files(here::here("R"), pattern = "\\.R$", full.names = TRUE), source))

leading_panel <- function(lead_months = 3, n_months = 120) {
  set.seed(42)
  x_values <- cumsum(rnorm(n_months))
  tibble(
    date = seq(as.Date("2000-01-01"), by = "month", length.out = n_months),
    recession = FALSE,
    x_series = x_values,
    y_series = dplyr::lag(x_values, lead_months)
  ) |>
    add_decade()
}

toy_panel <- function(n_months = 6) {
  tibble(
    date = seq(as.Date("1999-11-01"), by = "month", length.out = n_months),
    recession = c(FALSE, TRUE, TRUE, FALSE, FALSE, TRUE)[seq_len(n_months)],
    rising = seq_len(n_months),
    doubling = 2 * seq_len(n_months)
  ) |>
    add_decade()
}
