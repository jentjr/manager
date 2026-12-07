dataUI <- function(id) {
  ns <- NS(id)

  bslib::card_body(
    padding = 0,

    bslib::navset_pill(
      bslib::nav_panel(
        "Long Format",
        DTOutput(ns("data_table"))
      ),

      bslib::nav_panel(
        "Wide Format",
        DTOutput(ns("wide_table"))
      )
    )
  )
}
