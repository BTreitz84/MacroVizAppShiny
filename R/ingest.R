non_variable_columns <- c("date", "recession", "decade")
factor_sources <- c("french", "aqr", "q_factors", "robeco", "pastor", "yahoo", "fed_ebp")

variable_columns <- function(panel) {
  setdiff(names(panel), non_variable_columns)
}

read_legacy_workbook <- function(path) {
  workbook_names <- names(read_excel(path, n_max = 0))
  column_types <- case_when(
    workbook_names == "DATE" ~ "date",
    workbook_names == "decade" ~ "text",
    TRUE ~ "numeric"
  )
  read_excel(path, col_types = column_types) |>
    mutate(DATE = as.Date(DATE))
}

assert_legacy_names_exist <- function(legacy_workbook, catalog) {
  legacy_rows <- catalog_for_source(catalog, "legacy")
  missing_names <- setdiff(legacy_rows$legacy_name, names(legacy_workbook))
  if (length(missing_names) > 0) {
    stop("Catalog legacy names not found in workbook: ", paste(missing_names, collapse = ", "))
  }
  invisible(legacy_workbook)
}

assert_catalog_is_consistent <- function(catalog) {
  if (anyDuplicated(catalog$label) > 0) {
    stop("Catalog labels must be unique")
  }
  fetched_rows <- filter(catalog, source != "legacy")
  if (any(is.na(fetched_rows$source_id))) {
    stop("Every non-legacy catalog row needs a source_id")
  }
  if (anyDuplicated(fetched_rows[c("source", "source_id", "transform")]) > 0) {
    stop("Two catalog rows ask for the same source series with the same transform")
  }
  invisible(catalog)
}

assert_sources_complete <- function(catalog, fred_observations, factor_returns, shock_events = NULL, shadow_rates = NULL) {
  expected <- bind_rows(
    catalog_for_source(catalog, "fred") |> transmute(source = "fred", source_id),
    catalog_for_source(catalog, factor_sources) |> select(source, source_id),
    catalog_for_source(catalog, c("shocks", "shadow")) |> select(source, source_id),
    tibble(source = "fred", source_id = recession_series_id)
  )
  available <- bind_rows(
    distinct(fred_observations, source_id = series_id) |> mutate(source = "fred"),
    distinct(factor_returns, source, source_id),
    if (!is.null(shock_events)) distinct(shock_events, source_id = series_id) |> mutate(source = "shocks"),
    if (!is.null(shadow_rates)) distinct(shadow_rates, source_id = series_id) |> mutate(source = "shadow")
  )
  missing <- anti_join(expected, available, by = c("source", "source_id"))

  if (nrow(missing) > 0) {
    stop(
      "No raw data for: ", paste0(missing$source, ":", missing$source_id, collapse = ", "),
      ". Run the scripts in update_data/ and check their failure files."
    )
  }
  invisible(catalog)
}

assert_monthly_dates <- function(panel) {
  expected_dates <- seq(min(panel$date), max(panel$date), by = "month")
  is_complete_monthly <- length(expected_dates) == nrow(panel) && all(panel$date == expected_dates)
  if (!is_complete_monthly) {
    stop("Dates must be a complete, sorted monthly sequence; lags depend on it")
  }
  invisible(panel)
}
