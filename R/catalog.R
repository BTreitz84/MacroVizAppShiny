unit_labels <- c(
  yoy_pct = "YoY change, %",
  level_pct = "level, %",
  level_pp = "level, percentage points",
  level_hours = "level, hours per week",
  level_persons = "level, persons",
  level_index = "index level",
  factor_return_pct = "monthly return, %",
  std_dev = "standard deviations",
  growth_pct = "growth, % annualized",
  change_12m = "12-month change in cumulative return index",
  shock_pp = "shock, percentage points",
  shock_bp = "shock, basis points",
  unknown = "unit unverified"
)

read_catalog <- function() {
  read_csv(
    config_path("variable_catalog.csv"),
    col_types = cols(.default = col_character(), unit_confirmed = col_logical()),
    progress = FALSE
  )
}

catalog_for_source <- function(catalog, source_names) {
  filter(catalog, source %in% source_names)
}

grouped_choices <- function(catalog) {
  group_order <- factor(catalog$group, levels = unique(catalog$group))
  split(catalog$label, group_order)
}

unit_label <- function(variables, catalog) {
  units <- catalog$unit[match(variables, catalog$label)]
  unname(unit_labels[units])
}

axis_label <- function(variable, lag_months, catalog) {
  lag_text <- ifelse(lag_months > 0, paste0(", lagged ", lag_months, " months"), "")
  paste0(variable, lag_text, " (", unit_label(variable, catalog), ")")
}
