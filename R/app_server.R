min_pairs_to_plot <- 3
plot_resolution <- 110
download_width_inches <- 10
download_height_inches <- 6.5
download_dpi <- 200

require_enough_pairs <- function(pair) {
  validate(need(
    nrow(pair) >= min_pairs_to_plot,
    "Not enough overlapping months for these variables, lags and dates."
  ))
}

app_server <- function(panel, catalog) {
  overview <- data_overview(panel, catalog)

  function(input, output, session) {
    setBookmarkExclude(c("color_mode", "swap_vars", "download_png", "download_csv"))

    pair <- reactive({
      prepare_pair(
        panel, input$x_var, input$y_var, input$x_lag, input$y_lag,
        start = input$date_range[1], end = input$date_range[2]
      )
    })

    time_series_data <- reactive({
      variables <- unique(c(input$x_var, input$y_var))
      series_long(panel, variables, input$date_range[1], input$date_range[2])
    })

    lead_lag_data <- reactive({
      lag_scan(
        panel, input$x_var, input$y_var,
        start = input$date_range[1], end = input$date_range[2], method = input$correlation_method
      )
    })

    correlation_over_time_data <- reactive({
      correlation_over_time(
        pair(),
        show_rolling = input$show_rolling, window = input$rolling_window,
        show_expanding = input$show_expanding, start = input$expanding_start,
        method = input$correlation_method
      )
    })

    x_axis_label <- reactive(axis_label(input$x_var, input$x_lag, catalog))
    y_axis_label <- reactive(axis_label(input$y_var, input$y_lag, catalog))

    plot_mode <- reactive(if (identical(input$color_mode, "dark")) "dark" else "light")

    scatter_chart <- function(mode) {
      require_enough_pairs(pair())
      plot_scatter(
        pair(),
        x_label = x_axis_label(),
        y_label = y_axis_label(),
        method = input$method,
        show_se = input$show_se,
        highlight_decades = input$highlight_decades,
        mark_recessions = input$mark_recessions,
        mode = mode,
        correlation_method = input$correlation_method
      )
    }

    recession_spells_between <- function(dates) {
      window <- filter(panel, date >= min(dates), date <= max(dates))
      recession_spells(window$date, window$recession)
    }

    levels_chart <- function(mode) {
      series <- time_series_data()
      require_enough_pairs(distinct(series, date))
      variables <- unique(series$variable)
      facet_labels <- setNames(axis_label(variables, 0, catalog), variables)

      plot_time_series(
        series,
        spells = recession_spells_between(series$date),
        facet_labels = facet_labels,
        show_recessions = input$show_recessions,
        mode = mode
      )
    }

    standardized_chart <- function(mode) {
      series <- time_series_data()
      require_enough_pairs(distinct(series, date))
      variables <- unique(series$variable)
      series_labels <- setNames(axis_label(variables, 0, catalog), variables)

      plot_standardized_series(
        standardize_series(series),
        spells = recession_spells_between(series$date),
        series_labels = series_labels,
        show_recessions = input$show_recessions,
        mode = mode
      )
    }

    correlation_over_time_chart <- function(mode) {
      require_enough_pairs(pair())
      validate(need(input$show_rolling || input$show_expanding, "Tick rolling or expanding correlation."))
      correlations <- correlation_over_time_data()
      validate(need(nrow(correlations) > 0, "Not enough overlapping months for this window."))

      plot_correlation_over_time(
        correlations,
        full_sample_r = correlation_overall(pair(), input$correlation_method)$r,
        spells = recession_spells_between(correlations$date),
        x_label = x_axis_label(),
        y_label = y_axis_label(),
        show_recessions = input$show_recessions,
        mode = mode,
        correlation_method = input$correlation_method
      )
    }

    time_series_chart <- function(mode) {
      switch(
        input$time_view,
        "Levels" = levels_chart(mode),
        "Standardized" = standardized_chart(mode),
        "Correlation over time" = correlation_over_time_chart(mode)
      )
    }

    by_decade_chart <- function(mode) {
      require_enough_pairs(pair())
      plot_by_decade(
        pair(),
        x_label = x_axis_label(),
        y_label = y_axis_label(),
        show_regression = input$show_regression,
        show_correlation = input$show_correlation,
        mode = mode,
        correlation_method = input$correlation_method
      )
    }

    lead_lag_chart <- function(mode) {
      scan <- lead_lag_data()
      validate(need(any(!is.na(scan$r)), "Not enough overlapping months to scan these variables and dates."))
      plot_lag_scan(scan, input$x_var, input$y_var, mode = mode, correlation_method = input$correlation_method)
    }

    chart_for_tab <- function(tab, mode) {
      switch(
        tab,
        "Scatter" = scatter_chart(mode),
        "Over time" = time_series_chart(mode),
        "By decade" = by_decade_chart(mode),
        "Lead / lag" = lead_lag_chart(mode)
      )
    }

    data_for_tab <- function(tab) {
      switch(
        tab,
        "Scatter" = export_pair(pair(), x_axis_label(), y_axis_label()),
        "By decade" = export_pair(pair(), x_axis_label(), y_axis_label()),
        "Over time" = if (identical(input$time_view, view_correlation)) {
          export_correlation_over_time(correlation_over_time_data())
        } else {
          export_series(time_series_data())
        },
        "Lead / lag" = export_lag_scan(lead_lag_data()),
        "Data" = overview
      )
    }

    current_view <- function() {
      switch(input$tabs, "Over time" = input$time_view, NULL)
    }

    pair_summary <- reactive(summarise_pair(pair(), input$correlation_method))

    output$stat_correlation_title <- renderText(correlation_symbol(input$correlation_method))

    output$stat_correlation <- renderText(pair_summary()$correlation)
    output$stat_months <- renderText(pair_summary()$months)
    output$stat_period <- renderText(pair_summary()$period)

    output$scatter <- renderPlot(res = plot_resolution, bg = "transparent", scatter_chart(plot_mode()))
    output$time_series <- renderPlot(res = plot_resolution, bg = "transparent", time_series_chart(plot_mode()))
    output$by_decade <- renderPlot(res = plot_resolution, bg = "transparent", by_decade_chart(plot_mode()))
    output$lead_lag <- renderPlot(res = plot_resolution, bg = "transparent", lead_lag_chart(plot_mode()))
    output$overview <- renderReactable(overview_table(overview))

    observeEvent(input$swap_vars, {
      swapped <- swap_selection(input$x_var, input$y_var, input$x_lag, input$y_lag)
      updateSelectInput(session, "x_var", selected = swapped$x_var)
      updateSelectInput(session, "y_var", selected = swapped$y_var)
      updateSliderInput(session, "x_lag", value = swapped$x_lag)
      updateSliderInput(session, "y_lag", value = swapped$y_lag)
    })

    output$download_png <- downloadHandler(
      filename = function() download_filename(input$tabs, input$x_var, input$y_var, "png", current_view()),
      content = function(file) {
        chart <- with_source_note(chart_for_tab(input$tabs, "light"))
        ggsave(
          file, chart, device = "png", bg = "white",
          width = download_width_inches, height = download_height_inches, dpi = download_dpi
        )
      }
    )

    output$download_csv <- downloadHandler(
      filename = function() download_filename(input$tabs, input$x_var, input$y_var, "csv", current_view()),
      content = function(file) write_csv(data_for_tab(input$tabs), file)
    )
  }
}
