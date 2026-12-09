comparisonUI <- function(id) {
  ns <- NS(id)

  bslib::page_sidebar(
    sidebar = bslib::sidebar(
      h4("Comparisons"),

      selectInput(
        ns("comparison_group"),
        "Comparison Group",
        choices = NULL
      ),

      selectInput(
        ns("guidance_profile"),
        "Guidance Profile",
        choices = c(
          "epa_unified",
          "conservative",
          "site_specific"
        )
      )
    ),

    bslib::card(
      bslib::card_header(
        "Guidance"
      )
    ),

    bslib::card(
      bslib::card_header(
        "Comparisons"
      )
    ),

    DT::DTOutput(
      ns("comparison_table")
    )
  )
}
