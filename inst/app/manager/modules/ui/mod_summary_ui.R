summaryUI <- function(id) {
  ns <- NS(id)

  bslib::card(
    full_screen = TRUE,

    bslib::card_header(
      "Summary Statistics"
    ),

    DT::DTOutput(
      ns("table")
    )
  )
}
