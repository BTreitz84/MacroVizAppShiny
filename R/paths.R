project_path <- function(...) {
  here::here(...)
}

raw_data_path <- function(...) {
  project_path("data", "raw", ...)
}

processed_data_path <- function(...) {
  project_path("data", "processed", ...)
}

config_path <- function(file_name) {
  project_path("config", file_name)
}

secrets_path <- function(file_name) {
  project_path("secrets", file_name)
}
