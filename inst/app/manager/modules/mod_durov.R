durovServer <- function(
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
      #---------------------------------------
      # Schema metadata
      #---------------------------------------

      location_col <- reactive({
        req(data())

        location_var(
          data()
        )
      })

      #---------------------------------------
      # Populate selectors
      #---------------------------------------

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
      })

      #---------------------------------------
      # Filter data
      #---------------------------------------

      durov_data <- reactive({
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

      #---------------------------------------
      # Plot
      #---------------------------------------

      output$plot <- renderPlot({
        req(
          durov_data()
        )

        durov_plot(
          durov_data(),

          analyte_matching = input$matching
        )
      })
    }
  )
}
