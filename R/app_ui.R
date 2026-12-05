max_lag_months <- 24
default_x_variable <- "Federal Funds Rate"
default_y_variable <- "Consumer Price Index"
app_title <- "US Macro Visualizer"
app_tagline <- "How macro and factor series move together, and how that changes over time"
repository_url <- "https://github.com/BTreitz84/MacroVizAppShiny"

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
    condition = "input.tabs == 'Scatter'",
    radioButtons("method", "Fit", choices = c("lm", "loess", "gam"), inline = TRUE),
    checkboxInput("show_se", "Show confidence band", value = TRUE),
    checkboxInput("mark_recessions", "Mark recession months", value = TRUE),
    selectInput("highlight_decades", "Highlight decades", choices = levels(panel$decade), multiple = TRUE)
  )
}

time_series_controls <- function() {
  conditionalPanel(
    condition = "input.tabs == 'Over time'",
    checkboxInput("show_recessions", "Shade recessions", value = TRUE)
  )
}

decade_controls <- function() {
  conditionalPanel(
    condition = "input.tabs == 'By decade'",
    checkboxInput("show_regression", "Regression line per decade", value = TRUE),
    checkboxInput("show_correlation", "Correlation per decade", value = TRUE)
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

plot_tabs <- function() {
  navset_card_tab(
    id = "tabs",
    full_screen = TRUE,
    height = "calc(max(520px, 72vh))",
    nav_panel("Scatter", plotOutput("scatter", height = "100%")),
    nav_panel("Over time", plotOutput("time_series", height = "100%")),
    nav_panel("By decade", plotOutput("by_decade", height = "100%")),
    nav_panel("Data", reactableOutput("overview")),
    footer = card_footer(
      class = "text-muted small",
      "For educational, entertainment and informational purposes only; not investment advice. ",
      "Data: FRED (this product uses the FRED API but is not endorsed or certified by the Federal Reserve Bank of St. Louis), ",
      "Ken French Data Library, AQR, Global-q. ",
      tags$a(href = repository_url, target = "_blank", "Source and terms on GitHub")
    )
  )
}

app_ui <- function(panel, catalog) {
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
      decade_controls()
    ),
    useBusyIndicators(),
    stat_cards(),
    plot_tabs()
  )
}
