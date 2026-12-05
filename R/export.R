slugify <- function(text) {
  lowered <- tolower(text)
  dashed <- gsub("[^a-z0-9]+", "-", lowered)
  gsub("^-|-$", "", dashed)
}

download_filename <- function(tab, x_var, y_var, extension, view = NULL) {
  if (tab == "Data") {
    return(paste0("us-macro_variable-overview.", extension))
  }
  tab_part <- paste(c(slugify(tab), if (!is.null(view)) slugify(view)), collapse = "-")
  paste0("us-macro_", tab_part, "_", slugify(x_var), "_vs_", slugify(y_var), ".", extension)
}

export_pair <- function(pair, x_label, y_label) {
  exported <- pair |>
    transmute(date, recession, decade = as.character(decade), x, y)
  names(exported)[4:5] <- make.unique(c(x_label, y_label))
  exported
}

export_series <- function(series) {
  pivot_wider(series, names_from = variable, values_from = value)
}

export_lag_scan <- function(scan) {
  transmute(
    scan,
    lag_months_x_leads_y = lag,
    n_months = n,
    correlation = r
  )
}

with_source_note <- function(plot) {
  existing_caption <- ggplot2::get_labs(plot)$caption
  source_note <- paste0("Data: FRED, Ken French Data Library, AQR, Global-q. ", repository_url)
  plot + labs(caption = paste(c(existing_caption, source_note), collapse = "\n"))
}

export_correlation_over_time <- function(correlations) {
  transmute(correlations, date, series, n_months_in_window = n, correlation = r)
}

export_heatmap <- function(correlations) {
  transmute(correlations, variable_x = as.character(variable_x), variable_y = as.character(variable_y), correlation = r, n_months = n)
}

export_ranking <- function(ranking, anchor) {
  transmute(
    ranking, anchor = anchor, variable, group, correlation = r, n_months = n,
    lag_months_anchor_leads = lag
  )
}
