standardize_series <- function(series) {
  series |>
    group_by(variable) |>
    mutate(value = (value - mean(value)) / sd(value)) |>
    ungroup()
}

plot_standardized_series <- function(series, spells, series_labels, show_recessions = TRUE, mode = "light", selected_date = NULL) {
  palette <- plot_palette(mode)
  series <- mutate(series, variable = factor(variable, levels = names(series_labels)))

  plot <- ggplot(series, aes(date, value, colour = variable)) +
    geom_hline(yintercept = 0, colour = palette$recession, linewidth = 0.3) +
    geom_line(linewidth = 0.6) +
    scale_colour_manual(values = setNames(palette$series[seq_along(series_labels)], names(series_labels)), labels = series_labels, name = NULL) +
    labs(x = NULL, y = "Standard deviations from the series mean", title = "Both series, standardized") +
    theme_macro(mode) +
    guides(colour = guide_legend(nrow = length(series_labels)))

  if (show_recessions) {
    plot <- plot +
      geom_rect(
        data = spells,
        aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
        inherit.aes = FALSE, fill = palette$recession, alpha = 0.25
      ) +
      labs(caption = "grey bands = recessions")
  }

  plot + selected_month_line(selected_date, palette, series$date)
}

wrapped_pair_title <- function(y_label, x_label) {
  paste(strwrap(paste(y_label, "vs", x_label), width = 95), collapse = "
")
}

plot_correlation_over_time <- function(correlations, full_sample_r, spells, x_label, y_label,
                                       show_recessions = TRUE, mode = "light",
                                       correlation_method = "pearson", selected_date = NULL) {
  palette <- plot_palette(mode)
  series_names <- unique(correlations$series)
  line_colours <- setNames(palette$series[seq_along(series_names)], series_names)
  is_expanding <- startsWith(correlations$series, "Expanding")
  faded <- filter(correlations, is_expanding, n <= faded_until_months)
  solid <- filter(correlations, !is_expanding | n >= faded_until_months)
  caption <- if (any(is_expanding)) paste0("faint expanding line = fewer than ", faded_until_months, " months of data")
  subtitle <- wrapped_pair_title(y_label, x_label)

  plot <- ggplot(correlations, aes(date, r, colour = series)) +
    geom_hline(yintercept = 0, colour = palette$recession, linewidth = 0.4) +
    geom_line(data = faded, alpha = 0.35, linewidth = 0.8) +
    geom_line(data = solid, linewidth = 0.8) +
    scale_colour_manual(values = line_colours, name = NULL) +
    coord_cartesian(ylim = c(-1, 1)) +
    theme_macro(mode)

  if (!is.na(full_sample_r)) {
    plot <- plot +
      geom_hline(yintercept = full_sample_r, colour = palette$ink, linetype = "dashed", linewidth = 0.5)
    subtitle <- paste0(
      subtitle, "
Dashed line: full-sample ", correlation_symbol(correlation_method), " = ",
      formatC(full_sample_r, format = "f", digits = 2)
    )
  }

  if (show_recessions) {
    plot <- plot +
      geom_rect(
        data = spells,
        aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
        inherit.aes = FALSE, fill = palette$recession, alpha = 0.25
      )
    caption <- paste(c(caption, "grey bands = recessions"), collapse = "; ")
  }

  plot + selected_month_line(selected_date, palette, correlations$date) + labs(
    title = "Correlation over time", subtitle = subtitle, caption = caption,
    x = NULL, y = correlation_symbol(correlation_method)
  )
}

