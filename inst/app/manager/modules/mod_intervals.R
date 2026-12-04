intervalServer <- function(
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
      dist_data <- reactive({
        req(data())

        data() |>
          dplyr::group_by(
            location_id,
            param_name,
            default_unit
          ) |>
          estimate_distribution(
            keep_data_object = TRUE
          )
      })

      conf_results <- reactive({
        conf_int(
          dist_data(),
          conf.level = input$confidence_level
        )
      })

      tol_results <- reactive({
        tol_int(
          dist_data(),
          conf.level = input$confidence_level
        )
      })

      pred_results <- reactive({
        pred_int(
          dist_data(),
          k = input$future_obs
        )
      })

      output$conf_table <-
        DT::renderDT({
          conf_results()
        })

      output$tol_table <-
        DT::renderDT({
          tol_results()
        })

      output$pred_table <-
        DT::renderDT({
          pred_results()
        })
    }
  )
}
