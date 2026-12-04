statsServer <- function(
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

      distributions <- reactive({
        req(data())

        data() |>
          dplyr::group_by(
            location_id,
            param_name,
            default_unit
          ) |>
          estimate_distribution()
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

      decisions <- reactive({
        req(data())

        derive_decision(
          data()
        )
      })

      output$stats_summary_table <-
        DT::renderDT({
          stats_summary(
            data()
          )
        })

      output$distribution_table <-
        DT::renderDT({
          distributions()
        })

      output$comparison_table <-
        DT::renderDT({
          comparisons()
        })

      output$decision_table <-
        DT::renderDT({
          decisions()
        })
    }
  )
}
