net_of_label <- function(label, control_label) {
  if (is.null(control_label)) label else paste0(label, ", net of ", control_label)
}

partial_symbol <- function(method, control_label) {
  symbol <- correlation_symbol(method)
  if (is.null(control_label)) symbol else paste("Partial", symbol)
}

remove_control_effect <- function(pair) {
  if (nrow(pair) < 3) return(pair[0, setdiff(names(pair), "z")])
  pair |>
    mutate(x = unname(resid(lm(x ~ z))), y = unname(resid(lm(y ~ z)))) |>
    select(-z)
}
