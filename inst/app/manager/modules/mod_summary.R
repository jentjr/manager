summaryServer <- function(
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
      summary_data <- reactive({
        req(data())

        stats_summary(
          data()
        )
      })

      output$table <- DT::renderDT({
        summary_data()
      })
    }
  )
}
