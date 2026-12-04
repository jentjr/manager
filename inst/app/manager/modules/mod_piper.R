piperServer <- function(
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
      location_col <- reactive({
        req(data())

        location_var(
          data()
        )
      })

      analyte_col <- reactive({
        req(data())

        analyte_var(
          data()
        )
      })

      observe({
        req(data())

        loc_col <- location_col()

        locations <- sort(
          unique(
            stats::na.omit(
              data()[[loc_col]]
            )
          )
        )

        ana_col <- analyte_col()

        analytes <- sort(
          unique(
            stats::na.omit(
              data()[[ana_col]]
            )
          )
        )

        current_locations <- isolate(
          input$locations
        )

        selected_locations <- intersect(
          current_locations,
          locations
        )

        if (length(selected_locations) == 0) {
          selected_locations <- locations
        }

        updateSelectizeInput(
          session,
          "locations",
          choices = locations,
          selected = selected_locations,
          server = TRUE
        )

        current_scale <- isolate(
          input$scale_analyte
        )

        selected_scale <- intersect(
          current_scale,
          analytes
        )

        if (length(selected_scale) == 0) {
          selected_scale <- ""
        }

        updateSelectizeInput(
          session,
          "scale_analyte",
          choices = c(
            "None" = "",
            analytes
          ),
          selected = selected_scale,
          server = TRUE
        )
      })

      piper_data <- reactive({
        req(
          data(),
          input$locations
        )

        loc_col <- location_col()

        data() |>
          dplyr::filter(
            .data[[loc_col]] %in%
              input$locations
          )
      })

      output$plot <- renderPlot({
        req(
          piper_data()
        )

        piper_plot(
          piper_data(),

          analyte_matching = input$matching,

          scale_analyte = input$scale_analyte,

          transparency = input$transparency,

          pnt_size = input$point_size,

          label_size = input$label_size
        )
      })
    }
  )
}
