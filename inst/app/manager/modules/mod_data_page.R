dataPageServer <- function(id) {
  moduleServer(
    id,
    function(
      input,
      output,
      session
    ) {
      selected_data <- selectDataServer(
        "select_data",
        multiple = TRUE
      )

      analysis_data <- eventReactive(
        input$run_query,

        {
          req(
            selected_data()
          )

          selected_data()
        },

        ignoreInit = FALSE
      )

      dataServer(
        "data",
        analysis_data
      )

      analysis_data
    }
  )
}
