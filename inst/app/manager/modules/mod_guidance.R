guidanceServer <- function(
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
      guidance_data <- reactive({
        req(data())

        derive_decision(
          data()
        )
      })

      output$table <- DT::renderDT({
        guidance_data()
      })
    }
  )
}
