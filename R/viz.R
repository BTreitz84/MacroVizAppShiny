min_obs_per_decade <- 12

smooth_formula <- function(method) {
  if (method == "gam") y ~ s(x, bs = "cs") else y ~ x
}

correlation_subtitle <- function(pair) {
  overall <- correlation_overall(pair)
  paste0("n = ", overall$n, " months, correlation r = ", formatC(overall$r, format = "f", digits = 2))
}

plot_scatter <- function(pair, x_label, y_label, method = "lm", show_se = TRUE,
                         highlight_decades = character(), mark_recessions = TRUE, mode = "light") {
  assert_decades_have_colours(highlight_decades)
  palette <- plot_palette(mode)
  highlighted <- filter(pair, decade %in% highlight_decades)

  plot <- ggplot(pair, aes(x, y)) +
    labs(
      title = paste(y_label, "vs", x_label),
      subtitle = correlation_subtitle(pair),
      x = x_label,
      y = y_label
    ) +
    theme_macro(mode)

  if (nrow(highlighted) == 0) {
    plot <- plot + geom_point(colour = palette$ink, size = 1.2, alpha = 0.55)
  } else {
    plot <- plot +
      geom_point(data = filter(pair, !decade %in% highlight_decades), colour = palette$muted, size = 1.2) +
      geom_point(data = highlighted, aes(colour = decade), size = 1.8) +
      scale_colour_decade(name = "Decade", breaks = intersect(highlight_decades, as.character(highlighted$decade)))
  }

  plot <- plot +
    geom_smooth(method = method, formula = smooth_formula(method), se = show_se,
                colour = palette$ink, fill = palette$muted, linewidth = 0.9)

  if (mark_recessions) {
    plot <- plot +
      geom_point(data = filter(pair, recession %in% TRUE), shape = 4, size = 3, colour = palette$ink) +
      labs(caption = "x = recession month")
  }

  plot
}

plot_time_series <- function(series, spells, facet_labels, show_recessions = TRUE, mode = "light") {
  palette <- plot_palette(mode)
  series <- mutate(series, panel_title = facet_labels[variable])

  plot <- ggplot(series, aes(date, value)) +
    geom_line(aes(colour = variable), linewidth = 0.6) +
    facet_wrap(~ panel_title, ncol = 1, scales = "free_y") +
    scale_colour_manual(values = palette$series) +
    labs(x = NULL, y = NULL, title = "Both series over time") +
    guides(colour = "none") +
    theme_macro(mode) +
    theme(strip.text = element_text(face = "bold", hjust = 0))

  if (show_recessions) {
    plot <- plot +
      geom_rect(
        data = spells,
        aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
        inherit.aes = FALSE, fill = palette$recession, alpha = 0.25
      ) +
      labs(caption = "grey bands = recessions")
  }

  plot
}

plot_lag_scan <- function(scan, x_name, y_name, mode = "light") {
  palette <- plot_palette(mode)
  peak <- strongest_lag(scan)
  max_lag <- max(abs(scan$lag))

  ggplot(scan, aes(lag, r)) +
    geom_hline(yintercept = 0, colour = palette$recession, linewidth = 0.4) +
    geom_vline(xintercept = 0, colour = palette$recession, linetype = "dashed", linewidth = 0.4) +
    geom_line(colour = palette$series[1], linewidth = 0.8, na.rm = TRUE) +
    geom_point(colour = palette$series[1], size = 1.6, na.rm = TRUE) +
    geom_point(data = peak, colour = palette$series[2], size = 4) +
    scale_x_continuous(breaks = seq(-max_lag, max_lag, by = 6)) +
    coord_cartesian(ylim = c(-1, 1)) +
    labs(
      title = "Correlation by lead and lag",
      subtitle = paste0(
        "Strongest: r = ", formatC(peak$r, format = "f", digits = 2), " when ",
        describe_lead(peak$lag, x_name, y_name)
      ),
      x = paste0("Months (negative: ", y_name, " leads, positive: ", x_name, " leads)"),
      y = "Correlation r"
    ) +
    theme_macro(mode)
}

plot_by_decade <- function(pair, x_label, y_label, show_regression = TRUE, show_correlation = TRUE,
                           mode = "light") {
  assert_decades_have_colours(pair$decade)
  palette <- plot_palette(mode)

  plot <- ggplot(pair, aes(x, y)) +
    geom_point(aes(colour = decade), size = 1) +
    facet_wrap(~ decade) +
    scale_colour_decade() +
    labs(title = paste(y_label, "vs", x_label, "by decade"), x = x_label, y = y_label) +
    guides(colour = "none") +
    theme_macro(mode) +
    theme(
      panel.border = element_rect(colour = palette$recession, fill = NA, linewidth = 0.6),
      strip.background = element_rect(colour = palette$recession, fill = palette$grid, linewidth = 0.6),
      strip.text = element_text(face = "bold"),
      panel.spacing = unit(0.8, "lines")
    )

  if (show_regression) {
    enough_data <- pair |>
      group_by(decade) |>
      filter(n() >= min_obs_per_decade) |>
      ungroup()
    plot <- plot + geom_smooth(data = enough_data, method = "lm", formula = y ~ x, se = FALSE, colour = palette$ink)
  }

  if (show_correlation) {
    correlations <- correlation_by_decade(pair, min_obs_per_decade) |>
      mutate(label = ifelse(is.na(r), paste0("n = ", n, " (too few)"), paste0("r = ", formatC(r, format = "f", digits = 2))))
    plot <- plot +
      geom_text(data = correlations, aes(x = -Inf, y = Inf, label = label),
                hjust = -0.1, vjust = 1.5, inherit.aes = FALSE, size = 3.5, colour = palette$ink)
  }

  plot
}
