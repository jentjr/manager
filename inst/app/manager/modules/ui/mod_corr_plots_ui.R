correlationUI <- function(id) {
  ns <- NS(id)

  bslib::page_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      h4("Correlation Filters"),

      selectizeInput(
        ns("locations"),
        "Wells",
        choices = NULL,
        multiple = TRUE
      ),

      selectizeInput(
        ns("analytes"),
        "Parameters",
        choices = NULL,
        multiple = TRUE
      ),

      tags$hr(),

      helpText(
        "Select at least two analytes to generate a correlation matrix."
      )
    ),

    plotOutput(
      ns("plot"),
      height = "900px"
    )
  )
}
