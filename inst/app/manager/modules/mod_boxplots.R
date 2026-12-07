boxplotServer <- function(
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
        location_var(data())
      })

      analyte_col <- reactive({
        req(data())
        analyte_var(data())
      })

      observeEvent(
        data(),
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

          updateSelectizeInput(
            session,
            "locations",
            choices = locations,
            selected = locations,
            server = TRUE
          )

          updateSelectizeInput(
            session,
            "analytes",
            choices = analytes,
            selected = head(
              analytes,
              1
            ),
            server = TRUE
          )
        }
      )

      box_data <- reactive({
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

      fill_col <- reactive({
        req(box_data())

        if (!nzchar(input$fill)) {
          return(NULL)
        }

        switch(
          input$fill,

          location = location_var(
            box_data()
          ),

          NULL
        )
      })

      plots <- reactive({
        req(box_data())

        tryCatch(
          boxplot(
            box_data(),

            coef = input$coef,

            scale_y_trans = input$scale,

            fill = fill_col(),

            show_points = input$points,

            notch = input$notch,

            plot_ci = input$ci,

            standards = input$standards,

            pnt = input$pnt,

            coord_flip = input$flip,

            legend_title = input$legend_title,

            add_explanation = input$add_explanation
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

      output$plot_ui <- renderUI({
        .render_plot_list_ui(
          plots = plots(),
          ns = session$ns,
          prefix = "plot",
          height = 700
        )
      })

      observe({
        .render_plot_list_server(
          output = output,
          plots = plots(),
          prefix = "plot"
        )
      })
    }
  )
}
