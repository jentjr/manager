stiffServer <- function(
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

        updateSelectizeInput(
          session,

          "locations",

          choices = locations,

          selected = locations,

          server = TRUE
        )

        updateSelectizeInput(
          session,

          "scale_analyte",

          choices = c(
            "None" = "",
            analytes
          ),

          server = TRUE
        )
      })

      stiff_data <- reactive({
        req(
          data(),
          input$locations
        )

        data() |>

          dplyr::filter(
            .data[[location_col()]] %in%
              input$locations
          )
      })

      group_var <- reactive({
        switch(
          input$group_var,

          "Location" = location_var(
            stiff_data()
          ),

          sample_date_var(
            stiff_data()
          )
        )
      })

      facet_var <- reactive({
        switch(
          input$facet_var,

          "Location" = location_var(
            stiff_data()
          ),

          sample_date_var(
            stiff_data()
          )
        )
      })

      available_groups <- reactive({
        sort(
          unique(
            stiff_data()[[
              group_var()
            ]]
          )
        )
      })

      observe({
        groups <- available_groups()

        req(length(groups))

        updateSelectInput(
          session,

          "selected_group",

          choices = groups,

          selected = groups[1]
        )
      })

      output$plot_title <- renderText({
        paste(
          "Stiff Diagram:",
          input$selected_group
        )
      })

      static_plot <- reactive({
        req(
          input$selected_group
        )

        stiff_plot(
          stiff_data(),

          analyte_matching = input$matching,

          scale_analyte = input$scale_analyte,

          group_var = group_var(),

          group_filter = input$selected_group,

          facet_var = facet_var(),

          stiff_breaks = input$breaks,

          lines = input$lines
        )
      })

      output$plot <- renderPlot({
        req(
          !isTRUE(
            input$animate
          )
        )

        static_plot()
      })

      output$animation <- renderImage(
        {
          req(
            isTRUE(
              input$animate
            )
          )

          req(
            input$selected_group
          )

          tmpfile <- tempfile(
            fileext = ".gif"
          )

          anim <- stiff_time_plot(
            stiff_data() |>

              dplyr::filter(
                .data[[group_var()]] == input$selected_group
              ),

            analyte_matching = input$matching,

            scale_analyte = input$scale_analyte,

            group_var = group_var(),

            facet_var = facet_var(),

            stiff_breaks = input$breaks,

            lines = input$lines
          )

          gganimate::anim_save(
            filename = tmpfile,

            animation = anim,

            fps = input$fps
          )

          list(
            src = tmpfile,

            contentType = "image/gif"
          )
        },
        deleteFile = TRUE
      )
    }
  )
}
