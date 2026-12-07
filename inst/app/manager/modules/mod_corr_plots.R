correlationServer <- function(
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
              min(
                2,
                length(analytes)
              )
            ),
            server = TRUE
          )
        },
        ignoreInit = FALSE
      )

      output$plot <- renderPlot({
        req(
          input$locations,
          input$analytes
        )

        validate(
          need(
            length(
              input$analytes
            ) >=
              2,
            "Select at least two analytes."
          )
        )

        tryCatch(
          corr_plot(
            data(),

            constituents = input$analytes,

            sample_locations = input$locations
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
    }
  )
}
