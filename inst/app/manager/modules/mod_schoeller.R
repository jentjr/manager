schoellerServer <- function(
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

      schoeller_data <- reactive({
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
      # Facet variable
      #---------------------------------------

      facet_var <- reactive({
        req(
          schoeller_data()
        )

        switch(
          input$facet_var,

          "Location" = location_var(
            schoeller_data()
          ),

          sample_date_var(
            schoeller_data()
          )
        )
      })

      #---------------------------------------
      # Plot
      #---------------------------------------

      output$plot <- renderPlot({
        req(
          schoeller_data()
        )

        schoeller_plot(
          schoeller_data(),

          analyte_matching = input$matching,

          facet_var = facet_var(),

          lwt = input$line_width
        )
      })
    }
  )
}
