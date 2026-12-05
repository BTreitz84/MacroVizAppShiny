read_shadow_spec <- function() {
  read_csv(
    config_path("shadow_series.csv"),
    col_types = cols(.default = col_character(), header = col_logical(), skip = col_integer()),
    progress = FALSE
  )
}

shadow_raw_path <- function(...) {
  raw_data_path("shadow_rates", ...)
}

copy_shadow_sources <- function(spec, to = shadow_raw_path()) {
  files <- distinct(spec, source_folder, file)
  sources <- file.path(files$source_folder, files$file)
  missing <- sources[!file.exists(sources)]
  if (length(missing) > 0) stop("Shadow rate source files not found: ", paste(missing, collapse = ", "))
  if (anyDuplicated(files$file) > 0) stop("Two shadow rate source files share a file name")

  dir.create(to, recursive = TRUE, showWarnings = FALSE)
  file.copy(sources, file.path(to, files$file), overwrite = TRUE)
  tibble(
    file = files$file,
    md5 = unname(tools::md5sum(file.path(to, files$file))),
    bytes = file.size(file.path(to, files$file))
  )
}

read_one_shadow_series <- function(spec_row, folder) {
  series <- read_one_dated_series(spec_row, folder) |>
    mutate(date = first_of_month(date))
  if (anyDuplicated(series$date) > 0) {
    stop("More than one value per month in ", spec_row$file, " for ", spec_row$series_id)
  }
  series
}

read_shadow_rates <- function(spec, folder) {
  collect_fetches(spec$series_id, function(id) {
    read_one_shadow_series(spec[spec$series_id == id, ], folder)
  })
}

shadow_column <- function(shadow_rates, id, dates) {
  rows <- filter(shadow_rates, series_id == id)
  align_to_dates(dates, rows$date, rows$value)
}

shadow_index <- function(shadow_rates) {
  shadow_rates |>
    group_by(series_id) |>
    summarise(
      n_months = n(),
      first_month = min(date),
      last_month = max(date),
      mean = mean(value),
      sd = sd(value),
      min = min(value),
      max = max(value),
      .groups = "drop"
    )
}
