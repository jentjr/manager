trendsServer <- function(
  id,
  data,
  settings
) {
  moduleServer(
    id,
    function(
      input,
      output,
      session
    ) {
      trend_data <- reactive({
        req(
          data(),
          settings()
        )

        trend_summary(
          data(),
          method = settings()$trend_method,
          censored_method = settings()$censored_method,
          conf.level = settings()$confidence_level
        )
      })

      output$trend_table <- DT::renderDT({
        trend_data()
      })

      output$trend_plot <- renderPlot({
        series_plot(
          data(),
          trend = settings()$trend_method
        )
      })
    }
  )
}
