french_base_url <- "https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/ftp/"
french_file_stems <- c(
  "F-F_Research_Data_5_Factors_2x3",
  "F-F_Momentum_Factor",
  "F-F_ST_Reversal_Factor",
  "F-F_LT_Reversal_Factor"
)
french_missing_codes <- c(-99.99, -999)

aqr_base_url <- "https://www.aqr.com/-/media/AQR/Documents/Insights/Data-Sets/"
aqr_sheets <- tibble::tribble(
  ~file_name, ~sheet, ~value_column, ~source_id,
  "Quality-Minus-Junk-Factors-Monthly.xlsx", "MKT", "USA", "MKT",
  "Quality-Minus-Junk-Factors-Monthly.xlsx", "SMB", "USA", "SMB",
  "Quality-Minus-Junk-Factors-Monthly.xlsx", "HML Devil", "USA", "HML_Devil",
  "Quality-Minus-Junk-Factors-Monthly.xlsx", "UMD", "USA", "UMD",
  "Quality-Minus-Junk-Factors-Monthly.xlsx", "QMJ Factors", "USA", "QMJ",
  "Betting-Against-Beta-Equity-Factors-Monthly.xlsx", "BAB Factors", "USA", "BAB",
  "Time-Series-Momentum-Factors-Monthly.xlsx", "TSMOM Factors", "TSMOM", "TSMOM"
)

q_factors_url_template <- "https://global-q.org/uploads/1/2/2/6/122679606/q5_factors_monthly_%d.csv"
q_factors_years_to_try <- 3

factor_table <- function(source = character(), source_id = character(),
                         date = as.Date(character()), value = numeric()) {
  tibble(source = source, source_id = source_id, date = date, value = value)
}

parse_french_lines <- function(lines) {
  header <- lines[startsWith(lines, ",")][1]
  factor_names <- trimws(strsplit(header, ",")[[1]])[-1]
  monthly_lines <- lines[grepl("^\\s*[0-9]{6}\\s*,", lines)]

  read_csv(
    I(paste(monthly_lines, collapse = "\n")),
    col_names = c("month", factor_names),
    col_types = cols(.default = col_double(), month = col_character()),
    progress = FALSE
  ) |>
    pivot_longer(-month, names_to = "source_id", values_to = "value") |>
    transmute(
      source = "french",
      source_id,
      date = as.Date(paste0(month, "01"), format = "%Y%m%d"),
      value = ifelse(value %in% french_missing_codes, NA_real_, value)
    ) |>
    filter(!is.na(value))
}

fetch_french_file <- function(file_stem) {
  zip_path <- download_file(paste0(french_base_url, file_stem, "_CSV.zip"), ".zip")
  csv_name <- unzip(zip_path, list = TRUE)$Name[1]
  parse_french_lines(readLines(unz(zip_path, csv_name), warn = FALSE))
}

parse_excel_dates <- function(cells) {
  is_serial_number <- grepl("^[0-9]+(\\.[0-9]+)?$", cells)
  dates <- as.Date(rep(NA_character_, length(cells)))
  dates[is_serial_number] <- as.Date(as.numeric(cells[is_serial_number]), origin = "1899-12-30")
  dates[!is_serial_number] <- as.Date(cells[!is_serial_number], format = "%m/%d/%Y")
  dates
}

parse_aqr_rows <- function(rows, value_column, source_id) {
  header_row <- which(apply(rows, 1, function(row) value_column %in% row))[1]
  value_index <- which(unlist(rows[header_row, ]) == value_column)[1]
  body <- rows[(header_row + 1):nrow(rows), ]

  factor_table(
    source = "aqr",
    source_id = source_id,
    date = first_of_month(parse_excel_dates(body[[1]])),
    value = suppressWarnings(as.numeric(body[[value_index]])) * 100
  ) |>
    filter(!is.na(date), !is.na(value))
}

fetch_aqr_file <- function(workbook_name) {
  path <- download_file(paste0(aqr_base_url, workbook_name), ".xlsx")

  sheets <- filter(aqr_sheets, file_name == workbook_name)
  bind_rows(lapply(seq_len(nrow(sheets)), function(i) {
    rows <- suppressMessages(read_excel(path, sheet = sheets$sheet[i], col_names = FALSE, col_types = "text"))
    parse_aqr_rows(rows, sheets$value_column[i], sheets$source_id[i])
  }))
}

parse_q_factors_lines <- function(lines) {
  read_csv(I(paste(lines, collapse = "\n")), col_types = cols(.default = col_double()), progress = FALSE) |>
    pivot_longer(starts_with("R_"), names_to = "source_id", values_to = "value") |>
    transmute(
      source = "q_factors",
      source_id,
      date = as.Date(sprintf("%d-%02d-01", as.integer(year), as.integer(month))),
      value
    ) |>
    filter(!is.na(value))
}

fetch_q_factors <- function(this_year = as.integer(format(Sys.Date(), "%Y"))) {
  for (year in this_year:(this_year - q_factors_years_to_try)) {
    path <- tryCatch(
      suppressWarnings(download_file(sprintf(q_factors_url_template, year), ".csv")),
      error = function(e) NULL
    )
    if (!is.null(path)) return(parse_q_factors_lines(readLines(path, warn = FALSE)))
  }
  stop("No q-factors file found for ", this_year - q_factors_years_to_try, " to ", this_year)
}

robeco_url <- "https://www.robeco.com/docm/docu-robeco-data-sets-volatility-sorted-portfolios.xlsx"
robeco_factor_columns <- c("VOL", "CMS")

pastor_liquidity_url_template <- "https://faculty.wharton.upenn.edu/wp-content/uploads/2016/11/liq_data_1962_%d.txt"
pastor_years_to_try <- 3
pastor_missing_code <- -99

yahoo_chart_url_template <- "https://query1.finance.yahoo.com/v8/finance/chart/%s?period1=-2208988800&period2=%d&interval=1d"
yahoo_sp500_symbol <- "^GSPC"

parse_robeco_rows <- function(rows) {
  header_row <- which(apply(rows, 1, function(row) all(robeco_factor_columns %in% row)))[1]
  if (is.na(header_row)) stop("No header row with VOL and CMS in the Robeco sheet")
  body <- rows[(header_row + 1):nrow(rows), ]
  is_month_row <- grepl("^[0-9]+$", body[[1]])

  bind_rows(lapply(robeco_factor_columns, function(column) {
    column_index <- which(unlist(rows[header_row, ]) == column)[1]
    factor_table(
      source = "robeco",
      source_id = column,
      date = first_of_month(as.Date(as.numeric(body[[1]][is_month_row]), origin = "1899-12-30")),
      value = suppressWarnings(as.numeric(body[[column_index]][is_month_row])) * 100
    ) |>
      filter(!is.na(date), !is.na(value))
  }))
}

fetch_robeco <- function() {
  path <- download_file(robeco_url, ".xlsx")
  sheet <- grep("^VOL Factors", excel_sheets(path), value = TRUE)[1]
  if (is.na(sheet)) stop("No VOL Factors sheet in the Robeco file")
  parse_robeco_rows(suppressMessages(read_excel(path, sheet = sheet, col_names = FALSE, col_types = "text")))
}

parse_pastor_lines <- function(lines) {
  month_lines <- lines[grepl("^[0-9]{6}[[:space:]]", lines)]
  fields <- strsplit(trimws(month_lines), "[[:space:]]+")
  traded <- as.numeric(vapply(fields, function(one) one[4], character(1)))

  factor_table(
    source = "pastor",
    source_id = "traded",
    date = as.Date(paste0(vapply(fields, function(one) one[1], character(1)), "01"), format = "%Y%m%d"),
    value = ifelse(traded == pastor_missing_code, NA_real_, traded * 100)
  ) |>
    filter(!is.na(value))
}

fetch_pastor_liquidity <- function(this_year = as.integer(format(Sys.Date(), "%Y"))) {
  for (year in this_year:(this_year - pastor_years_to_try)) {
    path <- tryCatch(
      suppressWarnings(download_file(sprintf(pastor_liquidity_url_template, year), ".txt")),
      error = function(e) NULL
    )
    if (!is.null(path)) return(parse_pastor_lines(readLines(path, warn = FALSE)))
  }
  stop("No Pastor-Stambaugh liquidity file found for ", this_year - pastor_years_to_try, " to ", this_year)
}

parse_yahoo_chart <- function(json_text, source_id, last_month_end) {
  result <- jsonlite::fromJSON(json_text, simplifyVector = TRUE)$chart$result
  closes <- result$indicators$quote[[1]]$close[[1]]
  days <- as.Date(as.POSIXct(result$timestamp[[1]], origin = "1970-01-01", tz = "UTC"))

  tibble(date = first_of_month(days), close = closes) |>
    filter(!is.na(close), date <= first_of_month(last_month_end)) |>
    group_by(date) |>
    summarise(value = mean(close), .groups = "drop") |>
    mutate(source = "yahoo", source_id = source_id) |>
    select(source, source_id, date, value)
}

fetch_yahoo_sp500 <- function(today = Sys.Date()) {
  url <- sprintf(yahoo_chart_url_template, utils::URLencode(yahoo_sp500_symbol, reserved = TRUE), as.integer(as.numeric(as.POSIXct(today))))
  path <- download_file(url, ".json")
  parse_yahoo_chart(paste(readLines(path, warn = FALSE), collapse = ""), "SP500", last_complete_month_end(today))
}

fed_ebp_url <- "https://www.federalreserve.gov/econres/notes/feds-notes/ebp_csv.csv"
fed_ebp_columns <- c("gz_spread", "ebp")

parse_fed_ebp_lines <- function(lines) {
  read_csv(
    I(paste(lines, collapse = "\n")),
    col_types = cols(.default = col_double(), date = col_date()),
    progress = FALSE
  ) |>
    select(date, all_of(fed_ebp_columns)) |>
    pivot_longer(-date, names_to = "source_id", values_to = "value") |>
    transmute(source = "fed_ebp", source_id, date = first_of_month(date), value) |>
    filter(!is.na(value))
}

fetch_fed_ebp <- function() {
  parse_fed_ebp_lines(readLines(download_file(fed_ebp_url, ".csv"), warn = FALSE))
}

factor_fetchers <- function() {
  c(
    setNames(lapply(french_file_stems, function(stem) function() fetch_french_file(stem)), french_file_stems),
    setNames(
      lapply(unique(aqr_sheets$file_name), function(file) function() fetch_aqr_file(file)),
      unique(aqr_sheets$file_name)
    ),
    list(q_factors = fetch_q_factors, robeco = fetch_robeco, pastor = fetch_pastor_liquidity, yahoo = fetch_yahoo_sp500, fed_ebp = fetch_fed_ebp)
  )
}

download_factors <- function() {
  fetchers <- factor_fetchers()
  fetched <- collect_fetches(names(fetchers), function(name) fetchers[[name]]())

  list(returns = fetched$data, failures = fetched$failures)
}

summarise_factor_returns <- function(returns, fetched_at) {
  returns |>
    group_by(source, source_id) |>
    summarise(n_obs = n(), first_obs = min(date), last_obs = max(date), .groups = "drop") |>
    mutate(fetched_at = fetched_at)
}
