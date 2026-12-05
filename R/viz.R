series_colours <- c("#0072B2", "#D55E00")
recession_fill <- "grey70"
min_obs_per_decade <- 12

decade_colours <- c(
  "1920" = "#1F3A93",
  "1930" = "#D7191C",
  "1940" = "#F58231",
  "1950" = "#D4A800",
  "1960" = "#3CB44B",
  "1970" = "#00B5CC",
  "1980" = "#911EB4",
  "1990" = "#FF69B4",
  "2000" = "#8B5A2B",
  "2010" = "#00695C",
  "2020" = "#4D4D4D"
)

scale_colour_decade <- function(...) {
  scale_colour_manual(values = decade_colours, drop = FALSE, ...)
}

assert_decades_have_colours <- function(decades) {
  missing_decades <- setdiff(as.character(unique(decades)), names(decade_colours))
  if (length(missing_decades) > 0) {
    stop("No colour defined for decade(s) ", paste(missing_decades, collapse = ", "),
         ". Add them to decade_colours in R/viz.R.")
  }
}

theme_macro <- function() {
  theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold"),
      legend.position = "bottom"
    )
}

smooth_formula <- function(method) {
  if (method == "gam") y ~ s(x, bs = "cs") else y ~ x
}

correlation_subtitle <- function(pair) {
  overall <- correlation_overall(pair)
  paste0("n = ", overall$n, " months, correlation r = ", formatC(overall$r, format = "f", digits = 2))
}

plot_scatter <- function(pair, x_label, y_label, method = "lm", show_se = TRUE,
                         highlight_decades = character(), mark_recessions = TRUE) {
  plot <- ggplot(pair, aes(x, y)) +
    labs(
      title = paste(y_label, "vs", x_label),
      subtitle = correlation_subtitle(pair),
      x = x_label,
      y = y_label
    ) +
    theme_macro()

  if (length(highlight_decades) == 0) {
    plot <- plot + geom_point(colour = "grey30", size = 1.2, alpha = 0.7)
  } else {
    assert_decades_have_colours(highlight_decades)
    plot <- plot +
      geom_point(data = filter(pair, !decade %in% highlight_decades), colour = "grey80", size = 1.2) +
      geom_point(data = filter(pair, decade %in% highlight_decades), aes(colour = decade), size = 1.8) +
      scale_colour_decade(name = "Decade", breaks = intersect(highlight_decades, as.character(pair$decade)))
  }

  plot <- plot +
    geom_smooth(method = method, formula = smooth_formula(method), se = show_se,
                colour = "black", linewidth = 0.9)

  if (mark_recessions) {
    plot <- plot +
      geom_point(data = filter(pair, recession %in% TRUE), shape = 4, size = 3, colour = "black") +
      labs(caption = "x = recession month")
  }

  plot
}

plot_time_series <- function(series, spells, facet_labels, show_recessions = TRUE) {
  series <- mutate(series, panel_title = facet_labels[variable])

  plot <- ggplot(series, aes(date, value)) +
    geom_line(aes(colour = variable), linewidth = 0.5) +
    facet_wrap(~ panel_title, ncol = 1, scales = "free_y") +
    scale_colour_manual(values = series_colours) +
    labs(x = NULL, y = NULL, title = "Both series over time") +
    guides(colour = "none") +
    theme_macro() +
    theme(strip.text = element_text(face = "bold", hjust = 0))

  if (show_recessions) {
    plot <- plot +
      geom_rect(
        data = spells,
        aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
        inherit.aes = FALSE, fill = recession_fill, alpha = 0.35
      ) +
      labs(caption = "grey bands = recessions")
  }

  plot
}

plot_by_decade <- function(pair, x_label, y_label, show_regression = TRUE, show_correlation = TRUE) {
  assert_decades_have_colours(pair$decade)

  plot <- ggplot(pair, aes(x, y)) +
    geom_point(aes(colour = decade), size = 1) +
    facet_wrap(~ decade) +
    scale_colour_decade() +
    labs(title = paste(y_label, "vs", x_label, "by decade"), x = x_label, y = y_label) +
    guides(colour = "none") +
    theme_macro() +
    theme(
      panel.border = element_rect(colour = "grey40", fill = NA, linewidth = 0.6),
      strip.background = element_rect(colour = "grey40", fill = "grey92", linewidth = 0.6),
      strip.text = element_text(face = "bold"),
      panel.spacing = unit(0.8, "lines")
    )

  if (show_regression) {
    enough_data <- pair |>
      group_by(decade) |>
      filter(n() >= min_obs_per_decade) |>
      ungroup()
    plot <- plot + geom_smooth(data = enough_data, method = "lm", formula = y ~ x, se = FALSE, colour = "black")
  }

  if (show_correlation) {
    correlations <- correlation_by_decade(pair, min_obs_per_decade) |>
      mutate(label = ifelse(is.na(r), paste0("n = ", n, " (too few)"), paste0("r = ", formatC(r, format = "f", digits = 2))))
    plot <- plot +
      geom_text(data = correlations, aes(x = -Inf, y = Inf, label = label),
                hjust = -0.1, vjust = 1.5, inherit.aes = FALSE, size = 3.5)
  }

  plot
}
