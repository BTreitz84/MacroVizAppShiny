heatmap_tile_aspect <- 1 / 7

plot_correlation_heatmap <- function(correlations, anchor, anchor_side = "X", mode = "light",
                                     correlation_method = "pearson") {
  palette <- plot_palette(mode)
  anchor_name <- paste0(anchor, " (", anchor_side, " variable)")
  shown <- correlations |>
    mutate(
      variable = factor(variable, levels = rev(variable)),
      anchor_name = anchor_name,
      label = ifelse(is.na(r), "n/a", formatC(r, format = "f", digits = 2)),
      dark_tile = !is.na(r) & abs(r) > 0.55
    )

  ggplot(shown, aes(anchor_name, variable, fill = r)) +
    geom_tile(colour = palette$grid, linewidth = 0.4) +
    geom_text(aes(label = label, colour = dark_tile), size = 3.4) +
    scale_fill_gradient2(
      low = palette$diverging[["low"]], mid = palette$diverging[["mid"]], high = palette$diverging[["high"]],
      midpoint = 0, limits = c(-1, 1), na.value = palette$muted,
      name = correlation_symbol(correlation_method),
      guide = guide_colourbar(barwidth = unit(0.45, "cm"), barheight = unit(4.5, "cm"), title.position = "top")
    ) +
    scale_colour_manual(values = c("FALSE" = palette$ink, "TRUE" = "#FFFFFF"), guide = "none") +
    scale_x_discrete(position = "top", expand = expansion(add = 0.9)) +
    coord_fixed(ratio = heatmap_tile_aspect) +
    labs(
      title = paste("Correlation with", anchor),
      subtitle = paste(strwrap(paste0(
        nrow(shown), " variables, from most positive to most negative. ",
        "Grey = fewer than ", min_overlap_for_heatmap, " overlapping months."
      ), width = 60), collapse = "
"),
      x = NULL, y = NULL
    ) +
    theme_macro(mode) +
    theme(
      panel.grid = element_blank(),
      plot.title.position = "plot",
      axis.text.x = element_text(face = "bold"),
      axis.ticks = element_blank(),
      legend.position = "right",
      legend.direction = "vertical"
    )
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
