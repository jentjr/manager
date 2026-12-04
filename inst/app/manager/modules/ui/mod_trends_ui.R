trendsUI <- function(id) {
  ns <- NS(id)

  bslib::page_sidebar(
    sidebar = bslib::sidebar(
      h4("Trend Analysis"),

      selectInput(
        ns("trend_method"),
        "Trend Method",
        choices = c(
          "mann_kendall",
          "lm",
          "loess",
          "gam"
        )
      ),

      selectInput(
        ns("censored_method"),
        "Censored Method",
        choices = c(
          "auto",
          "cenken",
          "as_reported"
        )
      )
    ),

    bslib::card(
      bslib::card_header(
        "Trend Summary"
      ),

      DT::DTOutput(
        ns("trend_table")
      )
    )
  )
}
