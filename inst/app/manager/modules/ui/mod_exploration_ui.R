explorationUI <- function(id) {
  ns <- NS(id)

  bslib::navset_card_pill(
    bslib::nav_panel(
      "Time Series",
      timeSeriesUI(
        ns("series_plot")
      )
    ),

    bslib::nav_panel(
      "Boxplots",
      boxplotUI(
        ns("boxplot")
      )
    ),

    bslib::nav_panel(
      "Correlation",
      correlationUI(
        ns("correlation")
      )
    )
  )
}
