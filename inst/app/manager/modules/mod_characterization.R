characterizationServer <- function(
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
      characterizationOverviewServer(
        "overview",
        data
      )

      summaryServer(
        "summary",
        data
      )

      distributionServer(
        "distribution",
        data
      )

      outlierServer(
        "outliers",
        data
      )

      guidanceServer(
        "guidance",
        data
      )
    }
  )
}
