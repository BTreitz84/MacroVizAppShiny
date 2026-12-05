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
tab_relationships <- "Relationships"
tab_data <- "Data"

view_levels <- "Levels"
view_standardized <- "Standardized"
view_correlation <- "Correlation over time"
view_dots <- "Dots"
view_path <- "Connected path"
group_decades <- "Decades"
group_eras <- "Eras"
view_heatmap <- "Heatmap"
view_ranking <- "What moves with X"
ranking_at_zero <- "zero"
ranking_at_best <- "best"
relationship_plot_height <- "calc(max(480px, 66vh))"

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
    selectInput("preset", "Famous relationships", choices = preset_choices()),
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

correlation_method_control <- function() {
  conditionalPanel(
    condition = paste0("input.tabs != '", tab_data, "'"),
    radioButtons("correlation_method", "Correlation measure", choices = correlation_methods, inline = TRUE)
  )
}

scatter_controls <- function(panel) {
  dots_only <- paste0(on_tab(tab_scatter), " && input.scatter_view == '", view_dots, "'")
  path_only <- paste0(on_tab(tab_scatter), " && input.scatter_view == '", view_path, "'")

  tagList(
    conditionalPanel(
      condition = on_tab(tab_scatter),
      radioButtons("scatter_view", "View", choices = c(view_dots, view_path), inline = TRUE)
    ),
    conditionalPanel(
      condition = dots_only,
      radioButtons("method", "Fit", choices = c("lm", "loess", "gam"), inline = TRUE),
      checkboxInput("show_se", "Show confidence band", value = TRUE),
      checkboxInput("mark_recessions", "Mark recession months", value = TRUE),
      selectInput("highlight_decades", "Highlight decades", choices = levels(panel$decade), multiple = TRUE)
    ),
    conditionalPanel(
      condition = path_only,
      sliderInput("path_smoothing", "Path smoothing (months)", min = 1, max = 36, value = 12),
      helpText("Joins the months in time order. Colour runs from the oldest to the newest month.")
    )
  )
}

time_series_controls <- function() {
  correlation_view <- paste0(on_tab(tab_over_time), " && input.time_view == '", view_correlation, "'")

  tagList(
    conditionalPanel(
      condition = on_tab(tab_over_time),
      radioButtons("time_view", "View", choices = c(view_levels, view_standardized, view_correlation)),
      checkboxInput("show_recessions", "Shade recessions", value = TRUE)
    ),
    conditionalPanel(
      condition = correlation_view,
      checkboxInput("show_rolling", "Rolling correlation", value = TRUE),
      sliderInput("rolling_window", "Rolling window (months)", min = 12, max = 240, value = default_rolling_window, step = 6),
      checkboxInput("show_expanding", "Expanding correlation", value = TRUE),
      sliderInput("expanding_start", "Expanding: first window (months)", min = 6, max = 120, value = default_expanding_start, step = 1),
      helpText("Uses the X and Y lags chosen above.")
    )
  )
}

decade_controls <- function() {
  eras_selected <- paste0(on_tab(tab_by_decade), " && input.by_group == '", group_eras, "'")

  tagList(
    conditionalPanel(
      condition = on_tab(tab_by_decade),
      radioButtons("by_group", "Group by", choices = c(group_decades, group_eras), inline = TRUE),
      checkboxInput("show_regression", "Regression line per period", value = TRUE),
      checkboxInput("show_correlation", "Correlation per period", value = TRUE)
    ),
    conditionalPanel(
      condition = eras_selected,
      textInput("era_breaks", "Era start years", value = default_era_breaks),
      helpText(era_breaks_help)
    )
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

relationship_controls <- function(catalog) {
  groups <- names(grouped_choices(catalog))

  tagList(
    conditionalPanel(
      condition = on_tab(tab_relationships),
      radioButtons("relationship_view", "View", choices = c(view_heatmap, view_ranking)),
      helpText("The lag sliders are not used on this tab.")
    ),
    conditionalPanel(
      condition = paste0(on_tab(tab_relationships), " && input.relationship_view == '", view_heatmap, "'"),
      selectInput("heatmap_group", "Fill from a group", choices = c("Choose a group" = "", groups)),
      selectizeInput(
        "heatmap_vars", paste0("Variables (up to ", max_heatmap_variables, ")"),
        choices = grouped_choices(catalog), selected = default_heatmap_variables, multiple = TRUE,
        options = list(maxItems = max_heatmap_variables, plugins = list("remove_button"))
      )
    ),
    conditionalPanel(
      condition = paste0(on_tab(tab_relationships), " && input.relationship_view == '", view_ranking, "'"),
      radioButtons(
        "ranking_lag", "Compare at",
        choices = c("The same month" = ranking_at_zero, "Each variable's best lead or lag" = ranking_at_best)
      ),
      helpText("Ranks all other variables against the X variable. Click a row to open it on the Scatter tab.")
    )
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
    value_box(title = textOutput("stat_correlation_title", inline = TRUE), value = textOutput("stat_correlation")),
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
    nav_panel(
      tab_relationships,
      conditionalPanel(
        condition = paste0("input.relationship_view == '", view_heatmap, "'"),
        plotOutput("heatmap", height = relationship_plot_height)
      ),
      conditionalPanel(
        condition = paste0("input.relationship_view == '", view_ranking, "'"),
        layout_columns(
          col_widths = breakpoints(sm = 12, lg = c(7, 5)),
          plotOutput("ranking_plot", height = relationship_plot_height),
          div(style = paste0("max-height: ", relationship_plot_height, "; overflow-y: auto;"), reactableOutput("ranking_table"))
        )
      )
    ),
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
        correlation_method_control(),
        scatter_controls(panel),
        time_series_controls(),
        decade_controls(),
        lead_lag_controls(),
        relationship_controls(catalog),
        share_and_export_controls()
      ),
      useBusyIndicators(),
      stat_cards(),
      plot_tabs(build)
    )
  }
}
