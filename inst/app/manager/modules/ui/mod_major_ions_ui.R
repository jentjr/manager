majorIonsUI <- function(id) {
  ns <- NS(id)

  bslib::page_sidebar(
    sidebar = bslib::sidebar(
      h4(
        "Sample Filters"
      ),

      pickerInput(
        ns("locations"),
        "Locations",
        choices = character(0),
        multiple = TRUE
      ),

      dateRangeInput(
        ns("dates"),
        "Sample Dates"
      ),

      radioButtons(
        ns("completeness"),
        "Chemistry",
        c(
          "All Samples",
          "Complete Chemistry Only"
        )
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
