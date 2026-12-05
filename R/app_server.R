min_pairs_to_plot <- 3
plot_resolution <- 110

require_enough_pairs <- function(pair) {
  validate(need(
    nrow(pair) >= min_pairs_to_plot,
    "Not enough overlapping months for these variables, lags and dates."
  ))
}

app_server <- function(panel, catalog) {
  overview <- data_overview(panel, catalog)

  function(input, output, session) {
    pair <- reactive({
      prepare_pair(
        panel, input$x_var, input$y_var, input$x_lag, input$y_lag,
        start = input$date_range[1], end = input$date_range[2]
      )
    })

    plot_mode <- reactive(if (identical(input$color_mode, "dark")) "dark" else "light")

    pair_summary <- reactive(summarise_pair(pair()))

    output$stat_correlation <- renderText(pair_summary()$correlation)
    output$stat_months <- renderText(pair_summary()$months)
    output$stat_period <- renderText(pair_summary()$period)

    output$scatter <- renderPlot(res = plot_resolution, bg = "transparent", {
      require_enough_pairs(pair())
      plot_scatter(
        pair(),
        x_label = axis_label(input$x_var, input$x_lag, catalog),
        y_label = axis_label(input$y_var, input$y_lag, catalog),
        method = input$method,
        show_se = input$show_se,
        highlight_decades = input$highlight_decades,
        mark_recessions = input$mark_recessions,
        mode = plot_mode()
      )
    })

    output$time_series <- renderPlot(res = plot_resolution, bg = "transparent", {
      variables <- unique(c(input$x_var, input$y_var))
      series <- series_long(panel, variables, input$date_range[1], input$date_range[2])
      require_enough_pairs(distinct(series, date))
      window <- filter(panel, date >= min(series$date), date <= max(series$date))
      facet_labels <- setNames(axis_label(variables, 0, catalog), variables)

      plot_time_series(
        series,
        spells = recession_spells(window$date, window$recession),
        facet_labels = facet_labels,
        show_recessions = input$show_recessions,
        mode = plot_mode()
      )
    })

    output$by_decade <- renderPlot(res = plot_resolution, bg = "transparent", {
      require_enough_pairs(pair())
      plot_by_decade(
        pair(),
        x_label = axis_label(input$x_var, input$x_lag, catalog),
        y_label = axis_label(input$y_var, input$y_lag, catalog),
        show_regression = input$show_regression,
        show_correlation = input$show_correlation,
        mode = plot_mode()
      )
    })

    output$overview <- renderReactable(overview_table(overview))
  }
}
