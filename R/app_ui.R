max_lag_months <- 24
default_x_variable <- "Federal Funds Rate"
default_y_variable <- "Consumer Price Index"
app_title <- "US Macro Visualizer"
app_tagline <- "How macro and factor series move together, and how that changes over time"
repository_url <- "https://github.com/BTreitz84/MacroVizAppShiny"

tab_scatter <- "Scatter"
tab_over_time <- "Over time"
tab_by_period <- "By period"
tab_lead_lag <- "Lead / lag"
tab_relationships <- "Relationships"
tab_data <- "Data"

view_dots <- "Dots"
view_path <- "Connected path"
group_decades <- "Decades"
group_eras <- "Eras"
group_recessions <- "Recession vs expansion"
view_levels <- "Levels"
view_standardized <- "Standardized"
view_correlation <- "Correlation"
view_heatmap <- "Heatmap"
view_ranking <- "Ranking"
anchor_x <- "X"
anchor_y <- "Y"
ranking_at_zero <- "zero"
ranking_at_best <- "best"
default_top_k <- 10
control_none <- "(none)"
tab_plot_height <- "calc(max(440px, 56vh))"
relationship_plot_height <- "calc(max(520px, 66vh))"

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
    sliderInput("y_lag", "Y lag (months)", min = 0, max = max_lag_months, value = 0),
    conditionalPanel(
      condition = paste0("input.tabs != '", tab_data, "' && input.tabs != '", tab_relationships, "'"),
      selectInput(
        "control_var", "Control for (partial correlation)",
        choices = c(list("None" = control_none), choices), selected = control_none
      ),
      helpText("Removes the linear effect of this variable (same month) from both X and Y. Default: none.")
    )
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

toolbar <- function(...) {
  div(class = "toolbar-row d-flex flex-wrap align-items-end column-gap-4", ...)
}

toolbar_when <- function(condition, ...) {
  tagAppendAttributes(conditionalPanel(condition = condition, ...), class = "toolbar-contents")
}

toolbar_slider <- function(id, label, min, max, value, step = 1) {
  div(style = "width: 200px;", sliderInput(id, label, min = min, max = max, value = value, step = step, ticks = FALSE, width = "100%"))
}

toolbar_note <- function(text) {
  div(class = "text-muted small align-self-center mb-2", text)
}

scatter_plot_with_tooltip <- function() {
  div(
    style = "position: relative;",
    plotOutput(
      "scatter", height = tab_plot_height, fill = FALSE,
      hover = hoverOpts("scatter_hover", delay = 80, delayType = "debounce"),
      click = clickOpts("scatter_click")
    ),
    uiOutput("scatter_tooltip")
  )
}

variable_detail_card <- function() {
  card(
    card_header(textOutput("detail_title", inline = TRUE)),
    uiOutput("detail_facts"),
    plotOutput("detail_history", height = "190px", fill = FALSE),
    uiOutput("detail_actions"),
    fill = FALSE
  )
}

equals_view <- function(input_id, view) {
  paste0("input.", input_id, " == '", view, "'")
}

toolbar_styles <- function() {
  tags$head(tags$style(HTML(
    ".toolbar-contents { display: contents; }
     .toolbar-row .form-group, .toolbar-row .shiny-input-container { margin-bottom: 0.5rem; }
     .toolbar-row .shiny-input-container:not([style*='width']) { width: auto; }
     .scatter-tooltip { position: absolute; z-index: 100; pointer-events: none; padding: 0.25rem 0.6rem;
       font-size: 0.8rem; line-height: 1.35; white-space: nowrap; color: var(--bs-body-color);
       background: var(--bs-body-bg); border: 1px solid var(--bs-border-color); border-radius: 0.375rem;
       box-shadow: 0 2px 6px rgba(0, 0, 0, 0.18); }"
  )))
}

scatter_toolbar <- function(panel) {
  toolbar(
    radioButtons("scatter_view", "View", choices = c(view_dots, view_path), inline = TRUE),
    toolbar_when(
      equals_view("scatter_view", view_dots),
      radioButtons("method", "Fit", choices = c("lm", "loess", "gam"), inline = TRUE),
      checkboxInput("show_se", "Confidence band", value = TRUE),
      checkboxInput("mark_recessions", "Mark recession months", value = TRUE),
      div(style = "width: 240px;", selectInput(
        "highlight_decades", "Highlight decades", choices = levels(panel$decade), multiple = TRUE, width = "100%"
      ))
    ),
    toolbar_when(
      equals_view("scatter_view", view_path),
      toolbar_slider("path_smoothing", "Path smoothing (months)", 1, 36, 12),
      toolbar_note("Joins the months in time order. Colour runs from the oldest to the newest month.")
    ),
    uiOutput("selected_month_note", class = "w-100 text-muted small mb-2")
  )
}

over_time_toolbar <- function() {
  toolbar(
    radioButtons("time_view", "View", choices = c(view_levels, view_standardized, view_correlation), inline = TRUE),
    checkboxInput("show_recessions", "Shade recessions", value = TRUE),
    toolbar_when(
      equals_view("time_view", view_correlation),
      div(
        checkboxInput("show_rolling", "Rolling correlation", value = TRUE),
        toolbar_slider("rolling_window", "Window (months)", 12, 240, default_rolling_window, step = 6)
      ),
      div(
        checkboxInput("show_expanding", "Expanding correlation", value = TRUE),
        toolbar_slider("expanding_start", "First window (months)", 6, 120, default_expanding_start)
      ),
    )
  )
}

by_period_toolbar <- function() {
  toolbar(
    radioButtons("by_group", "Group by", choices = c(group_decades, group_eras, group_recessions), inline = TRUE),
    checkboxInput("show_regression", "Regression line per period", value = TRUE),
    checkboxInput("show_correlation", "Correlation per period", value = TRUE),
    toolbar_when(
      equals_view("by_group", group_eras),
      div(style = "width: 260px;", textInput("era_breaks", "Era start years", value = default_era_breaks, width = "100%")),
      toolbar_note(era_breaks_help)
    )
  )
}

lead_lag_toolbar <- function() {
  toolbar(toolbar_note(paste0(
    "Tries every lead and lag from -", max_scan_lag_months, " to +", max_scan_lag_months,
    " months. The lag sliders are not used on this tab."
  )))
}

relationships_toolbar <- function(catalog) {
  groups <- names(grouped_choices(catalog))

  toolbar(
    radioButtons("relationship_view", "View", choices = c(view_heatmap, view_ranking), inline = TRUE),
    radioButtons("anchor_side", "Compare with the", choices = c("X variable" = anchor_x, "Y variable" = anchor_y), inline = TRUE),
    toolbar_when(
      equals_view("relationship_view", view_heatmap),
      toolbar_slider("heatmap_k", "Top k correlated", 3, max_heatmap_variables - 1, default_top_k),
      div(style = "width: 200px;", selectInput("heatmap_group", "Or fill from a group", choices = c("Choose a group" = "", groups), width = "100%")),
      div(
        style = "flex: 1 1 360px; min-width: 280px;",
        selectizeInput(
          "heatmap_vars", paste0("Variables (up to ", max_heatmap_variables, "), add or remove freely"),
          choices = grouped_choices(catalog), selected = NULL, multiple = TRUE, width = "100%",
          options = list(maxItems = max_heatmap_variables, plugins = list("remove_button"))
        )
      )
    ),
    toolbar_when(
      equals_view("relationship_view", view_ranking),
      radioButtons(
        "ranking_lag", "Compare at",
        choices = c("The same month" = ranking_at_zero, "Each variable's best lead or lag" = ranking_at_best),
        inline = TRUE
      ),
      toolbar_slider("ranking_n", "Top n each side (chart)", 3, ranking_max_n, ranking_top_n),
      div(style = "width: 200px;", selectInput("ranking_group", "Only from group", choices = c(ranking_all_groups, groups), width = "100%")),
      toolbar_note("Click a row to open the pair on the Scatter tab.")
    ),
    toolbar_note("The lag sliders and the control variable are not used on this tab.")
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

plot_tabs <- function(panel, catalog, build) {
  navset_card_tab(
    id = "tabs",
    full_screen = TRUE,
    nav_panel(tab_scatter, scatter_toolbar(panel), scatter_plot_with_tooltip()),
    nav_panel(tab_over_time, over_time_toolbar(), plotOutput("time_series", height = tab_plot_height, fill = FALSE)),
    nav_panel(tab_by_period, by_period_toolbar(), plotOutput("by_period", height = tab_plot_height, fill = FALSE)),
    nav_panel(tab_lead_lag, lead_lag_toolbar(), plotOutput("lead_lag", height = tab_plot_height, fill = FALSE)),
    nav_panel(
      tab_relationships,
      relationships_toolbar(catalog),
      conditionalPanel(
        condition = equals_view("relationship_view", view_heatmap),
        plotOutput("heatmap", height = relationship_plot_height, fill = FALSE)
      ),
      conditionalPanel(
        condition = equals_view("relationship_view", view_ranking),
        layout_columns(
          col_widths = breakpoints(sm = 12, lg = c(6, 6)),
          plotOutput("ranking_plot", height = relationship_plot_height, fill = FALSE),
          div(style = paste0("max-height: ", relationship_plot_height, "; overflow-y: auto;"), reactableOutput("ranking_table"))
        )
      )
    ),
    nav_panel(
      tab_data,
      layout_columns(
        col_widths = breakpoints(sm = 12, lg = c(7, 5)),
        reactableOutput("overview"),
        variable_detail_card()
      )
    ),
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
      fillable = FALSE,
      title = page_title(),
      theme = app_theme(),
      window_title = app_title,
      sidebar = sidebar(
        width = 320,
        variable_controls(catalog),
        date_range_control(panel),
        correlation_method_control(),
        share_and_export_controls()
      ),
      useBusyIndicators(),
      toolbar_styles(),
      stat_cards(),
      plot_tabs(panel, catalog, build)
    )
  }
}
