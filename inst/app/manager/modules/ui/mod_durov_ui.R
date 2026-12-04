durovUI <- function(id) {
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
        selected = "normalized"
      )
    ),

    bslib::card(
      full_screen = TRUE,

      bslib::card_header(
        "Durov Diagram"
      ),

      plotOutput(
        ns("plot"),
        height = "900px"
      )
    )
  )
}
