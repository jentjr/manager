characterizeUI <- function(id) {
  ns <- NS(id)

  bslib::navset_card_pill(
    bslib::nav_panel(
      "Overview",

      characterizationOverviewUI(
        ns("overview")
      )
    ),

    nav_panel(
      "Statistics",
      summaryUI(
        ns("summary")
      )
    ),

    bslib::nav_panel(
      "Distributions",

      distributionUI(
        ns("distribution")
      )
    ),

    bslib::nav_panel(
      "Outliers",

      outliersUI(
        ns("outliers")
      )
    ),

    bslib::nav_panel(
      "Guidance",

      guidanceUI(
        ns("guidance")
      )
    )
  )
}
