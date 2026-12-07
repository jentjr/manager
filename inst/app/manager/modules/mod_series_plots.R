timeSeriesServer <- function(
  id,
  data
) {
  moduleServer(
    id,
    function(
      input,
      output,
      session
    ) {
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

      observeEvent(
        data(),
        {
          loc_col <- location_col()
          ana_col <- analyte_col()
          date_col <- sample_date_var(data())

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

          update_selector(
            "locations",
            locations,
            locations
          )

          update_selector(
            "analytes",
            analytes,
            head(analytes, 1)
          )

          observeEvent(
            list(data(), input$use_background),
            {
              if (!isTRUE(input$use_background)) {
                return()
              }

              date_col <- sample_date_var(data())

              dates <- data()[[date_col]]
              dates <- dates[!is.na(dates)]

              if (length(dates) > 0) {
                updateDateRangeInput(
                  session,
                  "background",
                  min = min(dates),
                  max = max(dates)
                )
              }
            }
          )
        },
        ignoreInit = FALSE
      )

      #------------------------------------------
      # Trend defaults
      #------------------------------------------

      observeEvent(
        input$trend,
        {
          if (
            identical(
              input$trend,
              "none"
            )
          ) {
            updateSelectInput(
              session,
              "trend_label",
              selected = "compact"
            )

            updateCheckboxInput(
              session,
              "trend_label_sig_only",
              value = TRUE
            )

            updateCheckboxInput(
              session,
              "trend_ci",
              value = FALSE
            )

            updateNumericInput(
              session,
              "trend_conf_level",
              value = 0.95
            )
          }
        }
      )

      #------------------------------------------
      # Filtered data
      #------------------------------------------

      ts_data <- reactive({
        req(
          input$locations,
          input$analytes
        )

        loc_col <- location_col()
        ana_col <- analyte_col()

        x <- data() |>
          dplyr::filter(
            .data[[loc_col]] %in%
              input$locations,
            .data[[ana_col]] %in%
              input$analytes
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
      # Background period
      #------------------------------------------

      background_dates <- reactive({
        if (!isTRUE(input$use_background)) {
          return(NULL)
        }

        bg <- input$background

        if (
          is.null(bg) ||
            length(bg) != 2 ||
            any(is.na(bg))
        ) {
          return(NULL)
        }

        as.Date(bg)
      })

      #------------------------------------------
      # Plot generation
      #------------------------------------------

      ts_plots <- reactive({
        req(ts_data())

        tryCatch(
          series_plot(
            ts_data(),

            layout = input$layout %||% "analyte",

            scale = input$scale %||% "free",

            scale_y_trans = input$scale_y_trans %||% "identity",

            trend = input$trend %||% "none",

            trend_ci = isTRUE(
              input$trend_ci
            ),

            trend_conf_level = input$trend_conf_level %||%
              0.95,

            trend_label = input$trend_label %||%
              "compact",

            trend_label_sig_only = isTRUE(
              input$trend_label_sig_only
            ),

            background = background_dates(),

            standards = isTRUE(
              input$standards
            ),

            short_name = isTRUE(
              input$short_name
            ),

            pnt = input$pnt,

            ncol = input$ncol
          ),

          error = function(e) {
            print(e)

            structure(
              list(
                message = paste(
                  class(e)[1],
                  e$message
                )
              ),
              class = "plot_error"
            )
          }
        )
      })

      #------------------------------------------
      # Plot output
      #------------------------------------------

      output$plot_ui <- renderUI({
        .render_plot_list_ui(
          plots = ts_plots(),
          ns = session$ns,
          prefix = "plot",
          height = 700
        )
      })

      observe({
        .render_plot_list_server(
          output = output,
          plots = ts_plots(),
          prefix = "plot"
        )
      })
    }
  )
}
