source_names <- c(
  fred = "FRED",
  french = "Ken French Data Library",
  aqr = "AQR Data Library",
  q_factors = "Global-q",
  legacy = "Frozen April 2023 workbook",
  shocks = "Published monetary policy shock series",
  shadow = "Published shadow short rate estimates",
  robeco = "Robeco data sets: volatility-sorted portfolios",
  pastor = "Pastor-Stambaugh liquidity factors",
  yahoo = "Yahoo Finance",
  fed_ebp = "Federal Reserve Board, FEDS Notes (excess bond premium)"
)

source_pages <- c(
  french = "https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/data_library.html",
  aqr = "https://www.aqr.com/Insights/Datasets",
  q_factors = "http://global-q.org/factors.html",
  robeco = "https://www.robeco.com/en-uk/insights/2022/04/data-sets-volatility-sorted-portfolios",
  pastor = "https://fnce.wharton.upenn.edu/profile/stambaug/",
  yahoo = "https://finance.yahoo.com/quote/%5EGSPC",
  fed_ebp = "https://www.federalreserve.gov/econres/notes/feds-notes/updating-the-recession-risk-and-the-excess-bond-premium-20161006.html"
)

frequency_notes <- c(
  monthly = "Monthly",
  daily = "Daily, averaged to months",
  weekly = "Weekly, averaged to months",
  quarterly = "Quarterly, carried across the three months of each quarter",
  event = "FOMC events, summed within each month; zero in months without an event, within the series' own sample"
)

transform_notes <- c(
  none = "As published",
  yoy_pct = "Year-over-year percent change, computed from the levels",
  cumulative_change_12m = "Monthly returns compounded into the value of $1 invested, then the 12-month change in that value",
  inverse_yoy_pct = "Quote inverted to units per US dollar, then year-over-year percent change"
)

read_build_issues <- function() {
  read_csv(processed_data_path(build_issues_file), col_types = cols(.default = col_character()), progress = FALSE)
}

source_link <- function(source, source_id) {
  if (identical(source, "fred") && !is.na(source_id)) {
    paste0("https://fred.stlouisfed.org/series/", source_id)
  } else if (source %in% names(source_pages)) {
    unname(source_pages[source])
  } else {
    NA_character_
  }
}

variable_facts <- function(variable, panel, catalog, issues) {
  entry <- catalog[catalog$label == variable, ]
  values <- panel[[variable]]
  seen <- !is.na(values)
  last_seen <- max(which(seen))
  source_text <- source_names[[entry$source]]
  if (!is.na(entry$source_id)) source_text <- paste0(source_text, ", series ", entry$source_id)
  if ("note" %in% names(entry) && !is.na(entry$note)) source_text <- paste0(source_text, "; ", entry$note)
  if (!is.na(entry$legacy_name) && entry$source == "legacy") source_text <- paste0(source_text, " (", entry$legacy_name, ")")

  tibble(
    item = c("Group", "Unit", "Source", "Frequency", "Transform", "Coverage", "Latest value", "Spread"),
    value = c(
      entry$group,
      paste0(unit_labels[[entry$unit]], if (!isTRUE(entry$unit_confirmed) && entry$unit != "unknown") " (not verified)" else ""),
      source_text,
      if (is.na(entry$native_frequency)) "Monthly" else frequency_notes[[entry$native_frequency]],
      transform_notes[[entry$transform]],
      paste0(
        format(min(panel$date[seen]), "%b %Y"), " to ", format(max(panel$date[seen]), "%b %Y"),
        ", ", format(sum(seen), big.mark = ","), " months"
      ),
      paste0(format_value(values[last_seen]), " in ", format(panel$date[last_seen], "%b %Y")),
      paste0(
        "mean ", format_value(mean(values[seen])), ", sd ", format_value(sd(values[seen])),
        ", range ", format_value(min(values[seen])), " to ", format_value(max(values[seen]))
      )
    )
  )
}

variable_issues <- function(variable, issues) {
  found <- issues[issues$variable == variable, ]
  if (nrow(found) == 0) character() else paste0(gsub("_", " ", found$check), ": ", found$detail)
}

plot_variable_history <- function(panel, variable, label, mode = "light") {
  palette <- plot_palette(mode)
  history <- panel[!is.na(panel[[variable]]), c("date", "recession")]
  history$value <- panel[[variable]][!is.na(panel[[variable]])]
  spells <- recession_spells(panel$date, panel$recession)
  spells <- spells[spells$end >= min(history$date), ]
  spells$start <- pmax(spells$start, min(history$date))

  ggplot(history, aes(date, value)) +
    geom_rect(
      data = spells, aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
      inherit.aes = FALSE, fill = palette$recession, alpha = 0.25
    ) +
    geom_line(colour = palette$series[1], linewidth = 0.6) +
    labs(x = NULL, y = NULL, title = label, caption = "grey bands = recessions") +
    theme_macro(mode) +
    theme(plot.title = element_text(size = 11))
}
