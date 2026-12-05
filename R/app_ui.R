max_lag_months <- 24
default_x_variable <- "Federal Funds Rate"
default_y_variable <- "Consumer Price Index"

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
    radioButtons("method", "Fit", choices = c("lm", "loess", "gam")),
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

app_ui <- function(panel, catalog) {
  fluidPage(
    titlePanel("US Macro Visualizer"),
    sidebarLayout(
      sidebarPanel(
        variable_controls(catalog),
        date_range_control(panel),
        scatter_controls(panel),
        time_series_controls(),
        decade_controls()
      ),
      mainPanel(
        tabsetPanel(
          id = "tabs",
          tabPanel("Scatter", plotOutput("scatter", height = "550px")),
          tabPanel("Over time", plotOutput("time_series", height = "550px")),
          tabPanel("By decade", plotOutput("by_decade", height = "650px")),
          tabPanel("Data", tableOutput("overview"))
        )
      )
    )
  )
}
