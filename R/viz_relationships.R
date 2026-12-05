heatmap_label_width <- 22

wrap_axis_text <- function(text, width) {
  vapply(text, function(one) paste(strwrap(one, width = width), collapse = "
"), character(1), USE.NAMES = FALSE)
}

plot_correlation_heatmap <- function(correlations, mode = "light", correlation_method = "pearson", anchor = NULL) {
  palette <- plot_palette(mode)
  variable_count <- nlevels(correlations$variable_x)
  show_numbers <- variable_count <= heatmap_label_limit
  legend_inside <- variable_count >= 8
  lower_triangle <- filter(correlations, as.integer(variable_x) <= as.integer(variable_y))
  has_anchor <- !is.null(anchor) && anchor %in% levels(correlations$variable_x)
  axis_label <- function(name) {
    marked <- if (has_anchor) ifelse(name == anchor, paste0(name, " *"), name) else name
    wrap_axis_text(marked, heatmap_label_width)
  }
  anchor_cells <- if (has_anchor) filter(lower_triangle, variable_x == anchor | variable_y == anchor) else lower_triangle[0, ]
  subtitle <- paste0(
    variable_count, " variables, ordered by similarity",
    if (has_anchor) "; the outlined row and column (*) is the anchor" else ""
  )

  plot <- ggplot(lower_triangle, aes(variable_x, variable_y, fill = r)) +
    geom_tile(colour = palette$grid, linewidth = 0.4) +
    geom_tile(data = anchor_cells, fill = NA, colour = palette$ink, linewidth = 0.7) +
    scale_fill_gradient2(
      low = palette$diverging[["low"]], mid = palette$diverging[["mid"]], high = palette$diverging[["high"]],
      midpoint = 0, limits = c(-1, 1), na.value = palette$muted,
      name = correlation_symbol(correlation_method),
      guide = guide_colourbar(barwidth = unit(0.45, "cm"), barheight = unit(4.5, "cm"), title.position = "top")
    ) +
    scale_x_discrete(limits = levels(correlations$variable_x), labels = axis_label) +
    scale_y_discrete(limits = rev(levels(correlations$variable_y)), labels = axis_label) +
    labs(
      title = "Correlation heatmap",
      subtitle = subtitle,
      caption = "Each pair uses the months both series have. Grey tile = fewer than 24 overlapping months.",
      x = NULL, y = NULL
    ) +
    theme_macro(mode) +
    theme(
      axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5, lineheight = 0.85),
      axis.text.y = element_text(lineheight = 0.85),
      panel.grid = element_blank(),
      legend.direction = "vertical",
      legend.position = if (legend_inside) "inside" else "right",
      legend.position.inside = c(0.85, 0.8)
    )

  if (show_numbers) {
    plot <- plot +
      geom_text(aes(label = formatC(r, format = "f", digits = 2), colour = abs(r) > 0.55), size = if (variable_count <= 12) 3.2 else 2.6, na.rm = TRUE) +
      scale_colour_manual(values = c("FALSE" = palette$ink, "TRUE" = "#FFFFFF"), guide = "none")
  }

  plot
}

plot_relationship_ranking <- function(ranking, target_label, best_lag = FALSE, mode = "light",
                                      correlation_method = "pearson", top_n = ranking_top_n, group = NULL) {
  palette <- plot_palette(mode)
  group_note <- if (is.null(group) || group %in% c("", ranking_all_groups)) "" else paste0(" Group: ", group, ".")
  shown <- top_relationships(ranking, top_n) |>
    mutate(
      label = if (best_lag) paste0(variable, " (", sprintf("%+d", lag), ")") else variable,
      label = factor(label, levels = label),
      direction = ifelse(r > 0, "positive", "negative")
    )

  ggplot(shown, aes(r, label, fill = direction)) +
    geom_vline(xintercept = 0, colour = palette$recession, linewidth = 0.4) +
    geom_col(width = 0.75) +
    geom_text(aes(label = formatC(r, format = "f", digits = 2), hjust = ifelse(r > 0, -0.15, 1.15)),
              size = 3.1, colour = palette$ink) +
    scale_fill_manual(values = c(positive = palette$series[1], negative = palette$series[2]), guide = "none") +
    scale_x_continuous(limits = c(-1.15, 1.3), breaks = seq(-1, 1, by = 0.5)) +
    labs(
      title = paste(strwrap(paste("What moves with", target_label), width = 42), collapse = "
"),
      subtitle = if (best_lag) {
        paste(strwrap(paste0(
          "Strongest correlation within ", max_scan_lag_months, " months either way. ",
          "Brackets: months by which ", target_label, " leads (+) or lags (-) the variable.", group_note
        ), width = 55), collapse = "
")
      } else {
        paste(strwrap(paste0(
          "Correlation at the same month, top ", top_n, " positive and negative.", group_note
        ), width = 55), collapse = "
")
      },
      x = correlation_symbol(correlation_method), y = NULL
    ) +
    theme_macro(mode) +
    theme(panel.grid.major.y = element_blank(), plot.title.position = "plot")
}

ranking_table <- function(ranking, best_lag = FALSE) {
  shown <- ranking |>
    arrange(desc(abs(r))) |>
    transmute(Variable = variable, Group = group, r = round(r, 2), Months = n, Lag = as.integer(lag))

  if (!best_lag) shown <- select(shown, -Lag)

  reactable(
    shown,
    searchable = TRUE, highlight = TRUE, striped = TRUE, compact = TRUE,
    defaultPageSize = 15, showPageSizeOptions = TRUE, pageSizeOptions = c(15, 30, 100),
    columns = list(
      Variable = colDef(minWidth = 150),
      Group = colDef(minWidth = 100),
      r = colDef(width = 60),
      Months = colDef(width = 80, format = colFormat(separators = TRUE))
    ),
    onClick = JS("function(rowInfo) {
      if (!rowInfo || !window.Shiny) return;
      var lag = rowInfo.row.Lag === undefined ? 0 : rowInfo.row.Lag;
      Shiny.setInputValue('ranking_pick', {variable: rowInfo.row.Variable, lag: lag, nonce: Math.random()}, {priority: 'event'});
    }"),
    style = list(cursor = "pointer"),
    theme = table_theme()
  )
}
