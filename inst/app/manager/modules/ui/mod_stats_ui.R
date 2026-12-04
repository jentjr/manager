statsUI <- function(id) {
  ns <- NS(id)

  bslib::page_sidebar(
    sidebar = bslib::sidebar(
      h4("Statistics"),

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
      ),

      selectInput(
        ns("distribution_method"),
        "Distribution Method",
        choices = c(
          "auto",
          "parametric",
          "ros_censored",
          "nonparametric"
        )
      )
    ),

    bslib::card(
      bslib::card_header(
        "Summary"
      ),

      DT::DTOutput(
        ns("stats_summary_table")
      )
    ),

    bslib::card(
      bslib::card_header(
        "Distributions"
      ),

      DT::DTOutput(
        ns("distribution_table")
      )
    ),

    bslib::card(
      bslib::card_header(
        "Guidance"
      ),

      DT::DTOutput(
        ns("decision_table")
      )
    ),

    bslib::card(
      bslib::card_header(
        "Comparisons"
      ),

      DT::DTOutput(
        ns("comparison_table")
      )
    )
  )
}
