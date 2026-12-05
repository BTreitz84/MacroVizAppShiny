source_compendium_columns <- c(
  "label", "group", "source_type", "source_id", "provider", "original_title", "units", "frequency",
  "seasonal_adjustment", "fred_release", "url", "citation_keys", "origin_status", "note"
)

fetch_fred_provenance_one <- function(id) {
  release <- fredr::fredr_series_release(series_id = id)
  release_sources <- fredr::fredr_release_sources(release_id = release$id[1])
  series <- fredr::fredr_series(series_id = id)

  tibble(
    series_id = id,
    release = release$name[1],
    provider = paste(release_sources$name, collapse = "; "),
    provider_link = release_sources$link[1],
    title = series$title[1],
    units = series$units[1],
    frequency = series$frequency[1],
    seasonal_adjustment = series$seasonal_adjustment[1],
    retrieved = Sys.Date()
  )
}

fetch_fred_provenance <- function(ids, pause_seconds = 0.6) {
  collect_fetches(ids, function(id) {
    Sys.sleep(pause_seconds)
    fetch_fred_provenance_one(id)
  })
}

read_source_references <- function() {
  read_csv(config_path("source_references.csv"), col_types = cols(.default = col_character()), progress = FALSE)
}

match_reference <- function(source, key, references) {
  candidates <- filter(references, .data$source == !!source)
  hits <- vapply(candidates$key_pattern, function(pattern) is.na(pattern) || grepl(pattern, key), logical(1))
  if (!any(hits)) return(candidates[0, ])
  candidates[which(hits)[1], ]
}

catalog_key <- function(entry) {
  if (identical(entry$source, "legacy")) entry$label else entry$source_id
}

source_row <- function(entry, provenance, references) {
  key <- catalog_key(entry)
  reference <- match_reference(entry$source, key, references)
  fred_row <- if (identical(entry$source, "fred")) filter(provenance, series_id == entry$source_id) else provenance[0, ]
  pick <- function(column) if (nrow(reference) == 1 && !is.na(reference[[column]])) reference[[column]] else NA_character_
  fred_value <- function(column) if (nrow(fred_row) == 1) fred_row[[column]] else NA_character_

  tibble(
    label = entry$label,
    group = entry$group,
    source_type = entry$source,
    source_id = entry$source_id,
    provider = coalesce(pick("provider"), fred_value("provider")),
    original_title = fred_value("title"),
    units = fred_value("units"),
    frequency = coalesce(fred_value("frequency"), entry$native_frequency),
    seasonal_adjustment = fred_value("seasonal_adjustment"),
    fred_release = fred_value("release"),
    url = coalesce(pick("url"), if (nrow(fred_row) == 1) paste0("https://fred.stlouisfed.org/series/", entry$source_id) else NA_character_),
    citation_keys = pick("citation_keys"),
    origin_status = coalesce(pick("origin_status"), if (nrow(fred_row) == 1) "verified (FRED API)" else "unknown"),
    note = coalesce(pick("note"), entry$note)
  )
}

build_source_table <- function(catalog, provenance, references) {
  catalog <- mutate(catalog, note = if ("note" %in% names(catalog)) note else NA_character_)
  rows <- lapply(seq_len(nrow(catalog)), function(i) source_row(catalog[i, ], provenance, references))
  recession <- tibble(label = "NBER recession indicator", group = "Recession shading", source = "fred", source_id = recession_series_id)
  rows[[length(rows) + 1]] <- source_row(
    mutate(recession, native_frequency = "monthly", note = NA_character_), provenance, references
  )
  bind_rows(rows)[source_compendium_columns]
}

check_bib_keys <- function(source_table, bib_path) {
  bib_keys <- sub("^@[A-Za-z]+\\{([^,]+),.*$", "\\1", grep("^@", readLines(bib_path, warn = FALSE), value = TRUE))
  used <- unique(unlist(strsplit(na.omit(source_table$citation_keys), ";\\s*")))
  tibble(key = setdiff(used, bib_keys))
}
