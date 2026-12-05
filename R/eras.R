default_era_breaks <- "1971, 1983, 2008, 2020"
first_era_year <- 1921
last_era_year <- 2100
max_eras <- 10

era_breaks_help <- paste0(
  "Type the start year of each era after the first, separated by commas, for example ",
  default_era_breaks, "."
)

parse_era_breaks <- function(text) {
  pieces <- trimws(strsplit(text, "[,;[:space:]]+")[[1]])
  pieces <- pieces[nzchar(pieces)]
  years <- suppressWarnings(as.integer(pieces))

  is_usable <- length(years) > 0 &&
    length(years) < max_eras &&
    !anyNA(years) &&
    all(years >= first_era_year & years <= last_era_year)

  if (!is_usable) return(NULL)
  sort(unique(years))
}

era_labels <- function(breaks) {
  starts <- breaks
  ends <- breaks[-1] - 1
  c(
    paste("Before", breaks[1]),
    if (length(breaks) > 1) paste(starts[-length(starts)], "to", ends),
    paste(breaks[length(breaks)], "on")
  )
}

assign_era <- function(dates, breaks) {
  years <- as.integer(format(dates, "%Y"))
  factor(findInterval(years, breaks) + 1, levels = seq_len(length(breaks) + 1), labels = era_labels(breaks))
}

era_colours <- function(breaks) {
  labels <- era_labels(breaks)
  setNames(unname(decade_colours)[seq_along(labels)], labels)
}
