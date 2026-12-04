outlierServer <- function(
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
      rosner_results <- reactive({
        req(
          data(),
          settings()$rosner_k
        )

        rosner_test(
          data(),
          k = settings()$rosner_k
        )
      })

      grubbs_results <- reactive({
        req(data())

        grubbs_test(
          data()
        )
      })

      dixon_results <- reactive({
        req(data())

        dixon_test(
          data()
        )
      })

      output$rosner_table <- DT::renderDT({
        rosner_results()
      })

      output$grubbs_table <- DT::renderDT({
        grubbs_results()
      })

      output$dixon_table <- DT::renderDT({
        dixon_results()
      })
    }
  )
}
