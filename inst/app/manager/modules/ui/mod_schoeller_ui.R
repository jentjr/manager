schoellerUI <- function(id) {
  ns <- NS(id)

  bslib::page_sidebar(
    sidebar = bslib::sidebar(
      selectizeInput(
        ns("locations"),
        "Locations",
        choices = NULL,
        multiple = TRUE
      ),

      selectInput(
        ns("matching"),
        "Analyte Matching",
        choices = c(
          "exact",
          "strict",
          "normalized"
        ),
        selected = "strict"
      ),

      radioButtons(
        ns("facet_var"),
        "Facet By",
        choices = c(
          "Location",
          "Sample Date"
        ),
        selected = "Location"
      ),

      numericInput(
        ns("line_width"),
        "Line Width",
        value = 1,
        min = 0.25,
        step = 0.25
      )
    ),

    bslib::card(
      full_screen = TRUE,

      bslib::card_header(
        "Schoeller Diagram"
      ),

      plotOutput(
        ns("plot"),
        height = "900px"
      )
    )
  )
}
