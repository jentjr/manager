chargeBalanceUI <- function(id) {
  ns <- NS(id)

  bslib::page_sidebar(
    sidebar = bslib::sidebar(
      h4(
        "Charge Balance QA/QC"
      ),

      numericInput(
        ns("threshold"),
        "Review Threshold (%)",
        value = 10,
        min = 0,
        max = 100,
        step = 1
      ),

      checkboxInput(
        ns("show_failures_only"),
        "Show Review Samples Only",
        value = FALSE
      ),

      hr(),

      downloadButton(
        ns("download_review"),
        "Export Review Samples"
      )
    ),

    bslib::layout_column_wrap(
      width = 1 / 3,

      bslib::value_box(
        title = "Excellent",
        value = textOutput(
          ns("excellent_n")
        ),
        theme = "success"
      ),

      bslib::value_box(
        title = "Acceptable",
        value = textOutput(
          ns("acceptable_n")
        ),
        theme = "warning"
      ),

      bslib::value_box(
        title = "Review",
        value = textOutput(
          ns("review_n")
        ),
        theme = "danger"
      )
    ),

    bslib::card(
      full_screen = TRUE,

      bslib::card_header(
        "Charge Balance Results"
      ),

      DT::DTOutput(
        ns("table")
      )
    )
  )
}
