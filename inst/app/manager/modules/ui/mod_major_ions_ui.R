majorIonsUI <- function(id) {
  ns <- NS(id)

  bslib::page_sidebar(
    sidebar = bslib::sidebar(
      h4(
        "Major Ions"
      ),

      checkboxInput(
        ns("show_complete_only"),
        "Complete Chemistry Only",
        value = FALSE
      )
    ),

    bslib::card(
      full_screen = TRUE,

      bslib::card_header(
        "Major Ion Summary"
      ),

      DT::DTOutput(
        ns("table")
      )
    )
  )
}
