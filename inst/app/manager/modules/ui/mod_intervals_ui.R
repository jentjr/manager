intervalsUI <- function(id) {
  ns <- NS(id)

  bslib::page_sidebar(
    sidebar = bslib::sidebar(
      h4("Interval Settings"),

      numericInput(
        ns("confidence_level"),
        "Confidence Level",
        value = 0.95,
        min = 0.80,
        max = 0.999
      ),

      numericInput(
        ns("future_obs"),
        "Prediction Interval K",
        value = 1,
        min = 1
      )
    ),

    bslib::card(
      bslib::card_header(
        "Confidence Intervals"
      ),

      DT::DTOutput(
        ns("conf_table")
      )
    ),

    bslib::card(
      bslib::card_header(
        "Tolerance Intervals"
      ),

      DT::DTOutput(
        ns("tol_table")
      )
    ),

    bslib::card(
      bslib::card_header(
        "Prediction Intervals"
      ),

      DT::DTOutput(
        ns("pred_table")
      )
    )
  )
}
