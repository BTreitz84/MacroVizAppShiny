here::i_am("scripts/build_source_compendium.R")
invisible(lapply(list.files(here::here("R"), pattern = "\\.R$", full.names = TRUE), source))

catalog <- read_catalog()
fred_ids <- c(filter(catalog, source == "fred")$source_id, recession_series_id)

fredr::fredr_set_key(read_fred_api_key())
fetched <- fetch_fred_provenance(unique(fred_ids))
write_with_directory(raw_data_path("fred", "fred_provenance.parquet"), function(p) write_parquet(fetched$data, p))
write_with_directory(raw_data_path("fred", "fred_provenance_failures.csv"), function(p) write_csv(fetched$failures, p))

source_table <- build_source_table(catalog, fetched$data, read_source_references())
write_with_directory(project_path("docs", "data_sources.csv"), function(p) write_csv(source_table, p, na = ""))

missing_keys <- check_bib_keys(source_table, project_path("docs", "references.bib"))
if (nrow(missing_keys) > 0) stop("Citation keys missing from docs/references.bib: ", paste(missing_keys$key, collapse = ", "))
