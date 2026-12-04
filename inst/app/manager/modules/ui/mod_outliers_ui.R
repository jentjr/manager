outliersUI <- function(id) {
  ns <- NS(id)

  bslib::page_sidebar(
    sidebar = bslib::sidebar(
      h4("Outlier Detection"),

      numericInput(
        ns("rosner_k"),
        "Rosner K",
        value = 3
      ),

      numericInput(
        ns("tukey_k"),
        "Tukey Multiplier",
        value = 3
      )
    ),

    bslib::card(
      bslib::card_header(
        "Rosner Test"
      ),

      DT::DTOutput(
        ns("rosner_table")
      )
    ),

    bslib::card(
      bslib::card_header(
        "Grubbs Test"
      ),

      DT::DTOutput(
        ns("grubbs_table")
      )
    ),

    bslib::card(
      bslib::card_header(
        "Dixon Test"
      ),

      DT::DTOutput(
        ns("dixon_table")
      )
    )
  )
}
