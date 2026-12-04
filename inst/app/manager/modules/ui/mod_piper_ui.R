piperUI <- function(id) {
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
        c(
          "exact",
          "strict",
          "normalized"
        )
      ),

      selectizeInput(
        ns("scale_analyte"),
        "Scale Analyte",
        choices = NULL
      )
    ),

    plotOutput(
      ns("plot"),
      height = 900
    )
  )
}
