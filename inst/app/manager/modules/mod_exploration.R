explorationServer <- function(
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
      timeSeriesServer(
        "series_plot",
        data
      )

      boxplotServer(
        "boxplot",
        data
      )

      correlationServer(
        "correlation",
        data
      )
    }
  )
}
