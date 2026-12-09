guidanceUI <- function(id) {
  ns <- NS(id)

  bslib::card(
    full_screen = TRUE,

    bslib::card_header(
      "Analysis Guidance"
    ),

    DT::DTOutput(
      ns("table")
    )
  )
}
