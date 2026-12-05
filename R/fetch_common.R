failure_table <- function(id = character(), error = character()) {
  tibble(id = id, error = error)
}

collect_fetches <- function(ids, fetch_one) {
  attempts <- lapply(ids, function(id) {
    tryCatch(
      list(data = fetch_one(id), failure = failure_table()),
      error = function(e) list(data = NULL, failure = failure_table(id, conditionMessage(e)))
    )
  })

  list(
    data = bind_rows(lapply(attempts, function(attempt) attempt$data)),
    failures = bind_rows(lapply(attempts, function(attempt) attempt$failure))
  )
}

download_file <- function(url, extension = "") {
  path <- tempfile(fileext = extension)
  download.file(url, path, mode = "wb", quiet = TRUE, method = "libcurl",
                headers = c("User-Agent" = "Mozilla/5.0"))
  path
}

first_of_month <- function(dates) {
  as.Date(format(dates, "%Y-%m-01"))
}

last_complete_month_end <- function(today = Sys.Date()) {
  first_of_month(today) - 1
}
