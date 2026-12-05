data_overview <- function(panel, catalog) {
  summarise_coverage(panel) |>
    left_join(catalog, by = c("variable" = "label")) |>
    transmute(
      Variable = variable,
      Group = group,
      Unit = unname(unit_labels[unit]),
      `Unit confirmed` = ifelse(unit_confirmed, "yes", "no"),
      Observations = n_obs,
      First = format(first_obs, "%Y-%m"),
      Last = format(last_obs, "%Y-%m")
    )
}

freshness_note <- function(build) {
  updated <- sub("^0", "", format(build$data_vintage, "%d %b %Y"))
  paste0("Data through ", format(build$sample_end, "%b %Y"), ", last updated ", updated, ".")
}

table_theme <- function(...) {
  reactableTheme(
    color = "var(--bs-body-color)",
    backgroundColor = "transparent",
    borderColor = "var(--bs-border-color)",
    stripedColor = "rgba(128, 128, 128, 0.08)",
    highlightColor = "rgba(128, 128, 128, 0.16)",
    inputStyle = list(backgroundColor = "transparent", color = "var(--bs-body-color)"),
    searchInputStyle = list(width = "100%"),
    ...
  )
}

overview_table <- function(overview) {
  reactable(
    overview,
    selection = "single",
    onClick = "select",
    searchable = TRUE,
    highlight = TRUE,
    striped = TRUE,
    compact = TRUE,
    defaultPageSize = 15,
    showPageSizeOptions = TRUE,
    pageSizeOptions = c(15, 30, 100),
    columns = list(
      Variable = colDef(minWidth = 220),
      Group = colDef(minWidth = 160),
      Observations = colDef(format = colFormat(separators = TRUE))
    ),
    theme = table_theme(rowSelectedStyle = list(backgroundColor = "rgba(63, 102, 214, 0.18)"))
  )
}
