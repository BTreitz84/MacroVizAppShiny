shock_reference_files <- c("shocks_fed_jk_m.csv")
shock_missing_markers <- c("", "NA", "N/A", "#N/A")
shock_earliest_date <- as.Date("1980-01-01")

read_shock_spec <- function() {
  read_csv(
    config_path("shock_series.csv"),
    col_types = cols(.default = col_character(), header = col_logical(), skip = col_integer()),
    progress = FALSE
  )
}

shock_source_folder <- function() {
  trimws(readLines(config_path("shock_source_folder.txt"), warn = FALSE)[1])
}

shock_raw_path <- function(...) {
  raw_data_path("shocks", ...)
}

parse_event_dates <- function(text) {
  text <- trimws(as.character(text))
  text[text %in% shock_missing_markers] <- NA_character_
  dates <- as.Date(rep(NA_real_, length(text)))

  is_serial <- !is.na(text) & grepl("^[0-9]{1,5}(\\.[0-9]+)?$", text)
  dates[is_serial] <- as.Date(as.numeric(text[is_serial]), origin = "1899-12-30")

  is_year_month <- !is.na(text) & grepl("^(19|20)[0-9]{2}(0[1-9]|1[0-2])$", text)
  dates[is_year_month] <- as.Date(paste0(text[is_year_month], "01"), format = "%Y%m%d")

  is_short_year <- !is.na(text) & grepl("^[0-9]{1,2}-[A-Za-z]{3}-[0-9]{2}$", text)
  dates[is_short_year] <- as.Date(text[is_short_year], format = "%d-%b-%y")

  for (date_format in c("%Y-%m-%d %H:%M", "%Y-%m-%d", "%m/%d/%Y", "%d-%b-%Y")) {
    still_missing <- is.na(dates) & !is.na(text)
    dates[still_missing] <- as.Date(text[still_missing], format = date_format)
  }
  dates
}

parse_shock_values <- function(text) {
  text <- trimws(as.character(text))
  text[text %in% shock_missing_markers] <- NA_character_
  suppressWarnings(as.numeric(text))
}

read_shock_table <- function(path, sheet, header, skip) {
  if (grepl("\\.csv$", path, ignore.case = TRUE)) {
    read_csv(path, col_types = cols(.default = col_character()), name_repair = "minimal", progress = FALSE)
  } else {
    read_excel(path, sheet = sheet, col_names = header, skip = skip, col_types = "text")
  }
}

read_one_dated_series <- function(spec_row, folder) {
  table <- read_shock_table(
    file.path(folder, spec_row$file),
    sheet = if (is.na(spec_row$sheet)) NULL else spec_row$sheet,
    header = spec_row$header,
    skip = spec_row$skip
  )
  date_position <- match(spec_row$date_column, names(table))
  value_position <- match(spec_row$value_column, names(table))
  if (is.na(date_position) || is.na(value_position)) {
    stop("Column not found in ", spec_row$file, ": ", spec_row$date_column, " / ", spec_row$value_column)
  }

  events <- tibble(
    date = parse_event_dates(table[[date_position]]),
    value = parse_shock_values(table[[value_position]])
  ) |>
    filter(!is.na(value))

  if (anyNA(events$date)) {
    stop(sum(is.na(events$date)), " events with an unreadable date in ", spec_row$file)
  }
  if (nrow(events) == 0 || min(events$date) < shock_earliest_date || max(events$date) > Sys.Date()) {
    stop("Event dates outside ", format(shock_earliest_date), " to today in ", spec_row$file)
  }
  mutate(events, series_id = spec_row$series_id, .before = 1)
}

read_shock_events <- function(spec, folder) {
  collect_fetches(spec$series_id, function(id) {
    read_one_dated_series(spec[spec$series_id == id, ], folder)
  })
}

copy_shock_sources <- function(spec, from, to = shock_raw_path()) {
  files <- unique(c(spec$file, shock_reference_files))
  dir.create(to, recursive = TRUE, showWarnings = FALSE)
  missing <- files[!file.exists(file.path(from, files))]
  if (length(missing) > 0) stop("Shock source files not found in ", from, ": ", paste(missing, collapse = ", "))
  file.copy(file.path(from, files), file.path(to, files), overwrite = TRUE)

  tibble(
    file = files,
    md5 = unname(tools::md5sum(file.path(to, files))),
    bytes = file.size(file.path(to, files))
  )
}

monthly_shocks <- function(events) {
  events |>
    mutate(month = first_of_month(date)) |>
    group_by(series_id, month) |>
    summarise(value = sum(value), n_events = n(), .groups = "drop") |>
    group_by(series_id) |>
    complete(month = seq(min(month), max(month), by = "month"), fill = list(value = 0, n_events = 0L)) |>
    ungroup() |>
    arrange(series_id, month)
}

shock_column <- function(monthly, id, dates) {
  rows <- filter(monthly, series_id == id)
  align_to_dates(dates, rows$month, rows$value)
}

shock_index <- function(events) {
  events |>
    group_by(series_id) |>
    summarise(
      n_events = n(),
      first_event = min(date),
      last_event = max(date),
      mean = mean(value),
      sd = sd(value),
      n_duplicate_dates = sum(duplicated(date)),
      .groups = "drop"
    )
}

compare_months <- function(ours, reference, series_id, reference_name) {
  joined <- inner_join(ours, reference, by = "month", suffix = c("", "_reference")) |>
    filter(!is.na(value_reference))
  tibble(
    series_id = series_id,
    reference = reference_name,
    n_months_compared = nrow(joined),
    n_months_differ = sum(abs(joined$value - joined$value_reference) > 1e-6),
    max_abs_difference = if (nrow(joined) > 0) max(abs(joined$value - joined$value_reference)) else NA_real_,
    first_month = if (nrow(joined) > 0) min(joined$month) else as.Date(NA),
    last_month = if (nrow(joined) > 0) max(joined$month) else as.Date(NA)
  )
}

authors_monthly_references <- function(folder) {
  jk <- read_csv(file.path(folder, "shocks_fed_jk_m.csv"), col_types = cols(.default = col_double()), progress = FALSE)
  bauer_swanson <- read_excel(
    file.path(folder, "monetary-policy-surprises-data.xlsx"), sheet = "Monthly (update 2023)", col_types = "numeric"
  )
  brw <- read_csv(file.path(folder, "brw-shock-series.csv"), col_types = cols(.default = col_character()), name_repair = "minimal", progress = FALSE)
  brw_month_text <- brw[["month"]]
  brw_month <- as.Date(ifelse(
    is.na(brw_month_text), NA_character_,
    paste0(sub("m.*$", "", brw_month_text), "-", sprintf("%02d", suppressWarnings(as.integer(sub("^.*m", "", brw_month_text)))), "-01")
  ))

  bind_rows(
    tibble(series_id = "jk_mp_median", month = as.Date(sprintf("%d-%02d-01", jk$year, jk$month)), value = jk$MP_median),
    tibble(series_id = "jk_cbi_median", month = as.Date(sprintf("%d-%02d-01", jk$year, jk$month)), value = jk$CBI_median),
    tibble(series_id = "bs_mps", month = as.Date(sprintf("%d-%02d-01", bauer_swanson$Year, bauer_swanson$Month)), value = bauer_swanson$MPS),
    tibble(series_id = "bs_mps_orth", month = as.Date(sprintf("%d-%02d-01", bauer_swanson$Year, bauer_swanson$Month)), value = bauer_swanson$MPS_ORTH),
    tibble(series_id = "brw_event", month = brw_month, value = parse_shock_values(brw[["BRW_monthly (updated)"]]))
  ) |>
    filter(!is.na(month))
}

shock_validation <- function(monthly, folder) {
  references <- authors_monthly_references(folder)
  ids <- intersect(unique(references$series_id), unique(monthly$series_id))

  bind_rows(lapply(ids, function(id) {
    compare_months(
      filter(monthly, series_id == id) |> select(month, value),
      filter(references, series_id == id) |> select(month, value),
      id, "authors' monthly file"
    )
  }))
}
