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

app_server <- function(panel, catalog, issues = read_build_issues()) {
  overview <- data_overview(panel, catalog)

  function(input, output, session) {
    setBookmarkExclude(c("color_mode", "swap_vars", "clear_selected_month", "scatter_hover", "scatter_click", "detail_use_x", "detail_use_y", "download_png", "download_csv", "heatmap_group", "ranking_pick", "preset"))

    control_variable <- reactive({
      control <- input$control_var
      if (is.null(control) || control %in% c("", control_none)) return(NULL)
      validate(need(!control %in% c(input$x_var, input$y_var), "The control variable must differ from X and Y."))
      control
    })

    pair <- reactive({
      prepare_pair(
        panel, input$x_var, input$y_var, input$x_lag, input$y_lag,
        start = input$date_range[1], end = input$date_range[2], control = control_variable()
      )
    })

    selected_month <- reactiveVal(NULL)

    scatter_points <- reactive({
      if (identical(input$scatter_view, view_path)) smooth_path(pair(), input$path_smoothing) else pair()
    })

    nearest_scatter_point <- function(event) {
      nearPoints(scatter_points(), event, xvar = "x", yvar = "y", threshold = scatter_pick_distance, maxpoints = 1)
    }

    time_series_data <- reactive({
      variables <- unique(c(input$x_var, input$y_var))
      series_long(panel, variables, input$date_range[1], input$date_range[2])
    })

    lead_lag_data <- reactive({
      lag_scan(
        panel, input$x_var, input$y_var,
        start = input$date_range[1], end = input$date_range[2], method = input$correlation_method,
        control = control_variable()
      )
    })

    heatmap_ranking <- reactive({
      rank_relationships(
        panel, catalog, anchor_variable(), input$date_range[1], input$date_range[2],
        method = input$correlation_method
      )
    })

    heatmap_variables <- reactive({
      if (length(input$heatmap_vars) > 0) {
        input$heatmap_vars
      } else {
        anchored_variable_set(heatmap_ranking(), anchor_variable(), input$heatmap_k)
      }
    })

    heatmap_data <- reactive({
      validate(need(length(setdiff(heatmap_variables(), anchor_variable())) >= 1, "Pick at least one variable besides the one you compare with."))
      anchor_correlations(panel, heatmap_variables(), anchor_variable(), input$date_range[1], input$date_range[2], input$correlation_method)
    })

    anchor_variable <- reactive({
      if (identical(input$anchor_side, anchor_y)) input$y_var else input$x_var
    })

    ranking_data <- reactive({
      rank_relationships(
        panel, catalog, anchor_variable(), input$date_range[1], input$date_range[2],
        method = input$correlation_method, best_lag = identical(input$ranking_lag, ranking_at_best)
      )
    })

    ranking_shown <- reactive(ranking_in_group(ranking_data(), input$ranking_group))

    correlation_over_time_data <- reactive({
      correlation_over_time(
        pair(),
        show_rolling = input$show_rolling, window = input$rolling_window,
        show_expanding = input$show_expanding, start = input$expanding_start,
        method = input$correlation_method
      )
    })

    x_axis_label <- reactive(net_of_label(axis_label(input$x_var, input$x_lag, catalog), control_variable()))
    y_axis_label <- reactive(net_of_label(axis_label(input$y_var, input$y_lag, catalog), control_variable()))

    plot_mode <- reactive(if (identical(input$color_mode, "dark")) "dark" else "light")

    connected_scatter_chart <- function(mode) {
      require_enough_pairs(pair())
      validate(need(
        nrow(smooth_path(pair(), input$path_smoothing)) >= min_pairs_to_plot,
        "Not enough overlapping months for this smoothing. Lower the smoothing or widen the dates."
      ))
      plot_connected_scatter(
        pair(),
        x_label = x_axis_label(),
        y_label = y_axis_label(),
        smoothing = input$path_smoothing,
        mode = mode,
        correlation_method = input$correlation_method,
        selected_date = selected_month()
      )
    }

    dots_scatter_chart <- function(mode) {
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
        correlation_method = input$correlation_method,
        selected_date = selected_month()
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
        mode = mode,
        selected_date = selected_month()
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
        mode = mode,
        selected_date = selected_month()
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
        correlation_method = input$correlation_method,
        selected_date = selected_month()
      )
    }

    time_series_chart <- function(mode) {
      switch(
        input$time_view,
        "Levels" = levels_chart(mode),
        "Standardized" = standardized_chart(mode),
        "Correlation" = correlation_over_time_chart(mode)
      )
    }

    scatter_chart <- function(mode) {
      switch(input$scatter_view, "Dots" = dots_scatter_chart(mode), "Connected path" = connected_scatter_chart(mode))
    }

    by_period_chart <- function(mode) {
      require_enough_pairs(pair())

      if (identical(input$by_group, group_eras)) {
        breaks <- parse_era_breaks(input$era_breaks)
        validate(need(!is.null(breaks), era_breaks_help))
        plot_by_era(
          pair(), breaks, x_axis_label(), y_axis_label(),
          input$show_regression, input$show_correlation, mode, input$correlation_method
        )
      } else if (identical(input$by_group, group_recessions)) {
        plot_by_recession(
          pair(), x_axis_label(), y_axis_label(),
          input$show_regression, input$show_correlation, mode, input$correlation_method
        )
      } else {
        plot_by_decade(
          pair(), x_axis_label(), y_axis_label(),
          input$show_regression, input$show_correlation, mode, input$correlation_method
        )
      }
    }

    lead_lag_chart <- function(mode) {
      scan <- lead_lag_data()
      validate(need(any(!is.na(scan$r)), "Not enough overlapping months to scan these variables and dates."))
      plot_lag_scan(scan, input$x_var, input$y_var, mode = mode, correlation_method = input$correlation_method) +
        labs(caption = if (!is.null(control_variable())) paste0("Partial correlation, controlling for ", control_variable()))
    }

    heatmap_chart <- function(mode) {
      plot_correlation_heatmap(
        heatmap_data(), anchor_variable(), anchor_side = if (identical(input$anchor_side, anchor_y)) "Y" else "X",
        mode = mode, correlation_method = input$correlation_method
      )
    }

    ranking_chart <- function(mode) {
      ranking <- ranking_shown()
      validate(need(nrow(ranking) > 0, "No variable in this group has enough overlapping months with this one."))
      plot_relationship_ranking(
        ranking, anchor_variable(),
        best_lag = identical(input$ranking_lag, ranking_at_best),
        mode = mode, correlation_method = input$correlation_method,
        top_n = input$ranking_n, group = input$ranking_group
      )
    }

    relationships_chart <- function(mode) {
      if (identical(input$relationship_view, view_heatmap)) heatmap_chart(mode) else ranking_chart(mode)
    }

    chart_for_tab <- function(tab, mode) {
      switch(
        tab,
        "Scatter" = scatter_chart(mode),
        "Over time" = time_series_chart(mode),
        "By period" = by_period_chart(mode),
        "Lead / lag" = lead_lag_chart(mode),
        "Relationships" = relationships_chart(mode)
      )
    }

    data_for_tab <- function(tab) {
      switch(
        tab,
        "Scatter" = export_pair(pair(), x_axis_label(), y_axis_label()),
        "By period" = export_pair(pair(), x_axis_label(), y_axis_label()),
        "Over time" = if (identical(input$time_view, view_correlation)) {
          export_correlation_over_time(correlation_over_time_data())
        } else {
          export_series(time_series_data())
        },
        "Lead / lag" = export_lag_scan(lead_lag_data()),
        "Relationships" = if (identical(input$relationship_view, view_heatmap)) {
          export_heatmap(heatmap_data(), anchor_variable())
        } else {
          export_ranking(ranking_shown(), anchor_variable())
        },
        "Data" = overview
      )
    }

    current_view <- function() {
      switch(
        input$tabs,
        "Scatter" = input$scatter_view,
        "Over time" = input$time_view,
        "By period" = input$by_group,
        "Relationships" = input$relationship_view,
        NULL
      )
    }

    pair_summary <- reactive(summarise_pair(pair(), input$correlation_method))

    output$stat_correlation_title <- renderText(partial_symbol(input$correlation_method, control_variable()))

    output$stat_correlation <- renderText(pair_summary()$correlation)
    output$stat_months <- renderText(pair_summary()$months)
    output$stat_period <- renderText(pair_summary()$period)

    output$scatter_tooltip <- renderUI({
      hover <- input$scatter_hover
      req(hover)
      point <- nearest_scatter_point(hover)
      req(nrow(point) == 1)

      lines <- point_description(
        point, input$x_var, input$y_var, input$x_lag, input$y_lag,
        smoothing = if (identical(input$scatter_view, view_path)) input$path_smoothing else 1
      )
      div(
        class = "scatter-tooltip",
        style = sprintf("left: %dpx; top: %dpx;", round(hover$coords_css$x) + 14, round(hover$coords_css$y) + 14),
        tags$b(lines[1]), lapply(lines[-1], function(line) tagList(tags$br(), line))
      )
    })

    output$selected_month_note <- renderUI({
      if (is.null(selected_month())) {
        "Hover over a point to see its month. Click it to mark that month on every chart."
      } else {
        tagList(
          paste0("Marked month: ", format(selected_month(), "%b %Y"), ". "),
          actionLink("clear_selected_month", "Clear")
        )
      }
    })

    observeEvent(input$scatter_click, {
      point <- nearest_scatter_point(input$scatter_click)
      selected_month(if (nrow(point) == 1) point$date else NULL)
    })

    observeEvent(input$clear_selected_month, selected_month(NULL))

    output$scatter <- renderPlot(res = plot_resolution, bg = "transparent", scatter_chart(plot_mode()))
    output$time_series <- renderPlot(res = plot_resolution, bg = "transparent", time_series_chart(plot_mode()))
    output$by_period <- renderPlot(res = plot_resolution, bg = "transparent", by_period_chart(plot_mode()))
    output$lead_lag <- renderPlot(res = plot_resolution, bg = "transparent", lead_lag_chart(plot_mode()))
    heatmap_height <- function() {
      tryCatch(heatmap_height_px(length(setdiff(heatmap_variables(), anchor_variable()))), error = function(e) heatmap_min_height_px)
    }
    output$heatmap <- renderPlot(res = plot_resolution, bg = "transparent", height = heatmap_height, heatmap_chart(plot_mode()))
    output$ranking_plot <- renderPlot(res = plot_resolution, bg = "transparent", ranking_chart(plot_mode()))
    output$ranking_table <- renderReactable({
      ranking <- ranking_shown()
      validate(need(nrow(ranking) > 0, "No variable has enough overlapping months with this one."))
      ranking_table(ranking, best_lag = identical(input$ranking_lag, ranking_at_best))
    })
    output$overview <- renderReactable(overview_table(overview))

    detail_variable <- reactive({
      selected <- getReactableState("overview", "selected")
      req(length(selected) == 1)
      overview$Variable[selected]
    })

    output$detail_title <- renderText({
      selected <- getReactableState("overview", "selected")
      if (length(selected) == 1) overview$Variable[selected] else "Variable detail"
    })

    output$detail_facts <- renderUI({
      selected <- getReactableState("overview", "selected")
      if (length(selected) != 1) {
        return(div(class = "text-muted", "Click a variable in the table to see its definition, source and history."))
      }
      variable <- overview$Variable[selected]
      entry <- catalog[catalog$label == variable, ]
      facts <- variable_facts(variable, panel, catalog, issues)
      link <- source_link(entry$source, entry$source_id)
      problems <- variable_issues(variable, issues)

      tagList(
        tags$dl(
          class = "row small mb-2",
          lapply(seq_len(nrow(facts)), function(i) {
            tagList(tags$dt(class = "col-4", facts$item[i]), tags$dd(class = "col-8 mb-1", facts$value[i]))
          })
        ),
        if (!is.na(link)) div(class = "small mb-2", tags$a(href = link, target = "_blank", "Open the source page")),
        lapply(problems, function(problem) div(class = "small text-warning-emphasis mb-1", paste("Data quality:", problem)))
      )
    })

    output$detail_history <- renderPlot(res = plot_resolution, bg = "transparent", {
      variable <- detail_variable()
      plot_variable_history(panel, variable, axis_label(variable, 0, catalog), plot_mode())
    })

    output$detail_actions <- renderUI({
      req(length(getReactableState("overview", "selected")) == 1)
      div(
        class = "d-flex gap-2",
        actionButton("detail_use_x", "Use as X", class = "btn-sm btn-outline-primary"),
        actionButton("detail_use_y", "Use as Y", class = "btn-sm btn-outline-primary")
      )
    })

    observeEvent(input$detail_use_x, {
      updateSelectInput(session, "x_var", selected = detail_variable())
      nav_select("tabs", tab_scatter, session = session)
    })

    observeEvent(input$detail_use_y, {
      updateSelectInput(session, "y_var", selected = detail_variable())
      nav_select("tabs", tab_scatter, session = session)
    })

    heatmap_filled_once <- FALSE

    observeEvent(
      list(anchor_variable(), input$heatmap_k, input$correlation_method, input$date_range),
      {
        keep_restored_selection <- !heatmap_filled_once && length(input$heatmap_vars) > 0
        heatmap_filled_once <<- TRUE
        if (keep_restored_selection) return()

        updateSelectizeInput(
          session, "heatmap_vars",
          selected = anchored_variable_set(heatmap_ranking(), anchor_variable(), input$heatmap_k)
        )
      }
    )

    observeEvent(input$heatmap_group, {
      group_variables <- setdiff(filter(catalog, group == input$heatmap_group)$label, anchor_variable())
      updateSelectizeInput(
        session, "heatmap_vars",
        selected = c(anchor_variable(), head(group_variables, max_heatmap_variables - 1))
      )
    }, ignoreInit = TRUE)

    observeEvent(input$ranking_pick, {
      anchor_is_y <- identical(input$anchor_side, anchor_y)
      sliders <- lag_to_sliders(input$ranking_pick$lag, input$anchor_side)
      updateSelectInput(session, if (anchor_is_y) "x_var" else "y_var", selected = input$ranking_pick$variable)
      updateSliderInput(session, "x_lag", value = sliders$x_lag)
      updateSliderInput(session, "y_lag", value = sliders$y_lag)
      nav_select("tabs", tab_scatter, session = session)
    })

    observeEvent(input$preset, {
      preset <- preset_selection(input$preset)
      req(nrow(preset) == 1)
      updateSelectInput(session, "x_var", selected = preset$x_var)
      updateSelectInput(session, "y_var", selected = preset$y_var)
      updateSliderInput(session, "x_lag", value = preset$x_lag)
      updateSliderInput(session, "y_lag", value = preset$y_lag)
      updateSelectInput(session, "control_var", selected = control_none)
    }, ignoreInit = TRUE)

    observeEvent(input$swap_vars, {
      swapped <- swap_selection(input$x_var, input$y_var, input$x_lag, input$y_lag)
      updateSelectInput(session, "x_var", selected = swapped$x_var)
      updateSelectInput(session, "y_var", selected = swapped$y_var)
      updateSliderInput(session, "x_lag", value = swapped$x_lag)
      updateSliderInput(session, "y_lag", value = swapped$y_lag)
    })

    download_height <- function() {
      showing_heatmap <- identical(input$tabs, "Relationships") && identical(input$relationship_view, view_heatmap)
      if (showing_heatmap) max(download_height_inches, heatmap_height() / plot_resolution) else download_height_inches
    }

    output$download_png <- downloadHandler(
      filename = function() download_filename(input$tabs, input$x_var, input$y_var, "png", current_view()),
      content = function(file) {
        chart <- with_source_note(chart_for_tab(input$tabs, "light"))
        ggsave(
          file, chart, device = "png", bg = "white",
          width = download_width_inches, height = download_height(), dpi = download_dpi
        )
      }
    )

    output$download_csv <- downloadHandler(
      filename = function() download_filename(input$tabs, input$x_var, input$y_var, "csv", current_view()),
      content = function(file) write_csv(data_for_tab(input$tabs), file)
    )
  }
}
