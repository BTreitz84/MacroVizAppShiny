max_lag_months <- 24
default_x_variable <- "Federal Funds Rate"
default_y_variable <- "Consumer Price Index"
app_title <- "US Macro Visualizer"
app_tagline <- "How macro and factor series move together, and how that changes over time"
repository_url <- "https://github.com/BTreitz84/MacroVizAppShiny"

tab_scatter <- "Scatter"
tab_over_time <- "Over time"
tab_by_decade <- "By decade"
tab_lead_lag <- "Lead / lag"
tab_data <- "Data"

on_tab <- function(tab) {
  paste0("input.tabs == '", tab, "'")
}

app_theme <- function() {
  bs_theme(
    version = 5,
    primary = "#3F66D6",
    base_font = font_google("Inter", local = FALSE),
    heading_font = font_google("Inter", local = FALSE)
  )
}

variable_controls <- function(catalog) {
  choices <- grouped_choices(catalog)
  tagList(
    selectInput("x_var", "X variable", choices = choices, selected = default_x_variable),
    selectInput("y_var", "Y variable", choices = choices, selected = default_y_variable),
    actionButton(
      "swap_vars", "Swap X and Y",
      icon = icon("right-left"), class = "btn-outline-secondary btn-sm w-100 mb-3"
    ),
    sliderInput("x_lag", "X lag (months)", min = 0, max = max_lag_months, value = 0),
    sliderInput("y_lag", "Y lag (months)", min = 0, max = max_lag_months, value = 0)
  )
}

date_range_control <- function(panel) {
  sliderInput(
    "date_range", "Date range",
    min = min(panel$date), max = max(panel$date),
    value = range(panel$date),
    step = 31, timeFormat = "%b %Y"
  )
}

scatter_controls <- function(panel) {
  conditionalPanel(
    condition = on_tab(tab_scatter),
    radioButtons("method", "Fit", choices = c("lm", "loess", "gam"), inline = TRUE),
    checkboxInput("show_se", "Show confidence band", value = TRUE),
    checkboxInput("mark_recessions", "Mark recession months", value = TRUE),
    selectInput("highlight_decades", "Highlight decades", choices = levels(panel$decade), multiple = TRUE)
  )
}

time_series_controls <- function() {
  conditionalPanel(
    condition = on_tab(tab_over_time),
    checkboxInput("show_recessions", "Shade recessions", value = TRUE)
  )
}

decade_controls <- function() {
  conditionalPanel(
    condition = on_tab(tab_by_decade),
    checkboxInput("show_regression", "Regression line per decade", value = TRUE),
    checkboxInput("show_correlation", "Correlation per decade", value = TRUE)
  )
}

lead_lag_controls <- function() {
  conditionalPanel(
    condition = on_tab(tab_lead_lag),
    helpText(paste0(
      "Tries every lead and lag from -", max_scan_lag_months, " to +", max_scan_lag_months,
      " months. The lag sliders are not used on this tab."
    ))
  )
}

share_and_export_controls <- function() {
  tagList(
    tags$hr(),
    div(
      class = "d-grid gap-2",
      bookmarkButton(label = "Share this view", icon = icon("link"), class = "btn-sm"),
      conditionalPanel(
        condition = paste0("input.tabs != '", tab_data, "'"),
        downloadButton("download_png", "Chart (PNG)", class = "btn-sm w-100")
      ),
      downloadButton("download_csv", "Data (CSV)", class = "btn-sm")
    )
  )
}

page_title <- function() {
  div(
    class = "d-flex align-items-center gap-3 w-100",
    span(class = "fw-semibold", app_title),
    span(class = "text-muted small d-none d-lg-inline", app_tagline),
    div(class = "ms-auto", input_dark_mode(id = "color_mode"))
  )
}

stat_cards <- function() {
  layout_columns(
    col_widths = breakpoints(sm = 12, md = 4),
    fill = FALSE,
    value_box(title = "Correlation (r)", value = textOutput("stat_correlation")),
    value_box(title = "Months used", value = textOutput("stat_months")),
    value_box(title = "Period", value = span(class = "fs-4", textOutput("stat_period", inline = TRUE)))
  )
}

plot_tabs <- function(build) {
  navset_card_tab(
    id = "tabs",
    full_screen = TRUE,
    height = "calc(max(520px, 72vh))",
    nav_panel(tab_scatter, plotOutput("scatter", height = "100%")),
    nav_panel(tab_over_time, plotOutput("time_series", height = "100%")),
    nav_panel(tab_by_decade, plotOutput("by_decade", height = "100%")),
    nav_panel(tab_lead_lag, plotOutput("lead_lag", height = "100%")),
    nav_panel(tab_data, reactableOutput("overview")),
    footer = card_footer(
      class = "text-muted small",
      freshness_note(build), " ",
      "For educational, entertainment and informational purposes only; not investment advice. ",
      "Data: FRED (this product uses the FRED API but is not endorsed or certified by the Federal Reserve Bank of St. Louis), ",
      "Ken French Data Library, AQR, Global-q. ",
      tags$a(href = repository_url, target = "_blank", "Source and terms on GitHub")
    )
  )
}

app_ui <- function(panel, catalog, build) {
  function(request) {
    page_sidebar(
      title = page_title(),
      theme = app_theme(),
      window_title = app_title,
      sidebar = sidebar(
        width = 320,
        variable_controls(catalog),
        date_range_control(panel),
        scatter_controls(panel),
        time_series_controls(),
        decade_controls(),
        lead_lag_controls(),
        share_and_export_controls()
      ),
      useBusyIndicators(),
      stat_cards(),
      plot_tabs(build)
    )
  }
}
