characterizationOverviewServer <- function(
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
      output$n_samples <- renderText({
        req(data())

        nrow(data())
      })

      output$n_locations <- renderText({
        req(data())

        dplyr::n_distinct(
          data()$location_id
        )
      })

      output$n_analytes <- renderText({
        req(data())

        dplyr::n_distinct(
          data()$param_name
        )
      })

      output$date_range <- renderText({
        req(data())

        paste(
          min(data()$sample_date),
          "to",
          max(data()$sample_date)
        )
      })
    }
  )
}
