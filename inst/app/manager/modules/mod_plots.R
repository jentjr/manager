plotServer <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    #------------------------------------------
    # Schema metadata
    #------------------------------------------

    location_col <- reactive({
      req(data())

      location_var(data())
    })

    analyte_col <- reactive({
      req(data())

      analyte_var(data())
    })

    #------------------------------------------
    # Populate selectors
    #------------------------------------------

    observe({
      req(data())

      tryCatch(
        {
          loc_col <- location_col()
          ana_col <- analyte_col()

          locations <- sort(
            unique(
              stats::na.omit(
                data()[[loc_col]]
              )
            )
          )

          analytes <- sort(
            unique(
              stats::na.omit(
                data()[[ana_col]]
              )
            )
          )

          update_selector <- function(
            input_id,
            choices,
            default_selected
          ) {
            current <- isolate(
              input[[input_id]]
            )

            preserved <- intersect(
              current,
              choices
            )

            selected <- if (length(preserved) > 0) {
              preserved
            } else {
              default_selected
            }

            updateSelectizeInput(
              session,
              inputId = input_id,
              choices = choices,
              selected = selected,
              server = TRUE
            )
          }

          #----------------------------------
          # Time Series
          #----------------------------------

          update_selector(
            "ts_locations",
            locations,
            locations
          )

          update_selector(
            "ts_analytes",
            analytes,
            head(
              analytes,
              1
            )
          )

          #----------------------------------
          # Boxplots
          #----------------------------------

          update_selector(
            "box_locations",
            locations,
            locations
          )

          update_selector(
            "box_analytes",
            analytes,
            head(
              analytes,
              1
            )
          )

          #----------------------------------
          # Correlation
          #----------------------------------

          update_selector(
            "corr_locations",
            locations,
            locations
          )

          update_selector(
            "corr_analytes",
            analytes,
            head(
              analytes,
              min(
                2,
                length(analytes)
              )
            )
          )
        },
        error = function(e) {
          message(
            "Plot selector update failed: ",
            e$message
          )
        }
      )
    })

    #------------------------------------------
    # Time Series Data
    #------------------------------------------

    ts_data <- reactive({
      req(
        input$ts_locations,
        input$ts_analytes
      )

      loc_col <- location_col()
      ana_col <- analyte_col()

      x <- data() |>

        dplyr::filter(
          .data[[loc_col]] %in%
            input$ts_locations,

          .data[[ana_col]] %in%
            input$ts_analytes
        )

      validate(
        need(
          nrow(x) > 0,
          "No observations available."
        )
      )

      x
    })

    #------------------------------------------
    # Boxplot Data
    #------------------------------------------

    box_data <- reactive({
      req(
        input$box_locations,
        input$box_analytes
      )

      loc_col <- location_col()
      ana_col <- analyte_col()

      x <- data() |>

        dplyr::filter(
          .data[[loc_col]] %in%
            input$box_locations,

          .data[[ana_col]] %in%
            input$box_analytes
        )

      validate(
        need(
          nrow(x) > 0,
          "No observations available."
        )
      )

      x
    })

    #------------------------------------------
    # Time Series Plots
    #------------------------------------------

    ts_plots <- reactive({
      req(ts_data())

      tryCatch(
        series_plot(
          ts_data(),
          layout = input$layout,
          scale = input$scale,
          scale_y_trans = input$scale_y_trans,
          trend = input$trend,
          trend_ci = input$trend_ci,
          trend_conf_level = input$trend_conf_level,
          trend_label = input$trend_label,
          trend_label_sig_only = input$trend_label_sig_only,
          background = input$background,
          standards = input$ts_standards,
          short_name = input$ts_short_name,
          pnt = input$ts_pnt
          ncol = input$ts_ncol
        ),

        error = function(e) {
          structure(
            list(
              message = e$message
            ),

            class = "plot_error"
          )
        }
      )
    })

    output$ts_plot_ui <- renderUI({
      .render_plot_list_ui(
        plots = ts_plots(),
        ns = session$ns,
        prefix = "ts_plot",
        height = 700
      )
    })

    observe({
      .render_plot_list_server(
        output = output,
        plots = ts_plots(),
        prefix = "ts_plot"
      )
    })

    #------------------------------------------
    # Boxplots
    #------------------------------------------

    box_plots <- reactive({
      req(box_data())

      tryCatch(
        boxplot(
          box_data(),
          coef = input$box_coef,
          scale_y_trans = input$box_scale,
          fill = input$box_fill,
          show_points = input$box_points,
          notch = input$box_notch,
          plot_ci = input$box_ci,
          standards = input$box_standards,
          pnt = input$box_pnt,
          coord_flip = input$box_flip,
          legend_title = input$box_legend_title,
          add_explantion = input$box_add_explanation
        ),

        error = function(e) {
          structure(
            list(
              message = e$message
            ),

            class = "plot_error"
          )
        }
      )
    })

    output$box_plot_ui <- renderUI({
      .render_plot_list_ui(
        plots = box_plots(),
        ns = session$ns,
        prefix = "box_plot",
        height = 700
      )
    })

    observe({
      .render_plot_list_server(
        output = output,
        plots = box_plots(),
        prefix = "box_plot"
      )
    })

    #------------------------------------------
    # Correlation Plot
    #------------------------------------------

    output$corr_plot <- renderPlot({
      req(
        input$corr_locations,
        input$corr_analytes
      )

      validate(
        need(
          length(
            input$corr_analytes
          ) >=
            2,
          "Select at least two analytes."
        )
      )

      tryCatch(
        corr_plot(
          data(),
          constituents = input$corr_analytes,
          sample_locations = input$corr_locations
        ),

        error = function(e) {
          validate(
            need(
              FALSE,
              e$message
            )
          )
        }
      )
    })
  })
}
