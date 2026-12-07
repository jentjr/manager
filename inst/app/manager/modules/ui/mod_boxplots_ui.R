boxplotUI <- function(id) {
  ns <- NS(id)

  bslib::page_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      h4("Boxplot Filters"),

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

      h4("Boxplot Options"),

      numericInput(
        ns("coef"),
        "Whisker Coefficient",
        value = 1.5,
        min = 0
      ),

      selectInput(
        ns("scale"),
        "Y Scale",
        choices = c(
          "identity",
          "log10",
          "log2",
          "log",
          "sqrt"
        ),
        selected = "identity"
      ),

      selectInput(
        ns("fill"),
        "Fill By",
        choices = c(
          "None" = "",
          "Location" = "location"
        ),
        selected = ""
      ),

      textInput(
        ns("legend_title"),
        "Legend Title",
        "Location"
      ),

      checkboxInput(
        ns("add_explanation"),
        "Add Explanation",
        FALSE
      ),

      checkboxInput(
        ns("points"),
        "Show Points",
        FALSE
      ),

      checkboxInput(
        ns("notch"),
        "Show Notches",
        FALSE
      ),

      checkboxInput(
        ns("ci"),
        "Show Mean CI",
        FALSE
      ),

      checkboxInput(
        ns("standards"),
        "Show Standards",
        FALSE
      ),

      checkboxInput(
        ns("flip"),
        "Flip Axes",
        FALSE
      ),

      numericInput(
        ns("pnt"),
        "Point Size",
        value = 2,
        min = 0.5,
        step = 0.5
      )
    ),

    uiOutput(
      ns("plot_ui")
    )
  )
}
