comparisonServer <- function(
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
      observe({
        req(data())

        choices <- intersect(
          c(
            "location_id",
            "param_name",
            ".water_class",
            ".location_class",
            ".well_type"
          ),

          names(data())
        )

        updateSelectInput(
          session,
          "comparison_group",
          choices = choices,
          selected = choices[[1]]
        )
      })

      comparisons <- reactive({
        req(
          data(),
          input$comparison_group
        )

        compare_groups(
          data(),
          compare = input$comparison_group
        )
      })

      output$comparison_table <-
        DT::renderDT({
          comparisons()
        })
    }
  )
}
