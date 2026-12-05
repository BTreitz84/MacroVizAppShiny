scatter_pick_distance <- 12

shift_months <- function(date, months) {
  seq(date, by = paste(months, "month"), length.out = 2)[2]
}

format_value <- function(value) {
  formatC(value, format = "f", digits = 2, big.mark = ",")
}

point_description <- function(point, x_name, y_name, x_lag = 0, y_lag = 0, smoothing = 1) {
  month_text <- format(point$date, "%b %Y")
  header <- if (smoothing > 1) paste0(smoothing, "-month average to ", month_text) else month_text

  source_month <- function(lag) {
    if (lag > 0) paste0(" (", format(shift_months(point$date, -lag), "%b %Y"), ")") else ""
  }

  c(
    header,
    paste0(x_name, source_month(x_lag), ": ", format_value(point$x)),
    paste0(y_name, source_month(y_lag), ": ", format_value(point$y))
  )
}

selected_month_marker <- function(points, selected_date, palette) {
  if (is.null(selected_date)) return(list())
  chosen <- filter(points, date == selected_date)
  if (nrow(chosen) == 0) return(list())

  list(
    geom_point(data = chosen, shape = 21, size = 5, stroke = 1.3, colour = palette$ink, fill = NA),
    geom_text(
      data = chosen, aes(label = format(date, "%b %Y")),
      vjust = -1.6, size = 3.6, fontface = "bold", colour = palette$ink
    )
  )
}

selected_month_line <- function(selected_date, palette, dates) {
  if (is.null(selected_date) || selected_date < min(dates) || selected_date > max(dates)) return(list())
  list(geom_vline(xintercept = selected_date, linetype = "dashed", colour = palette$ink, linewidth = 0.5))
}
