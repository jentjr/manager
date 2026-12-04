stiffUI <- function(id) {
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

      selectizeInput(
        ns("scale_analyte"),
        "Scale Analyte",
        choices = NULL,
        multiple = FALSE
      ),

      radioButtons(
        ns("group_var"),
        "Group By",
        choices = c(
          "Location",
          "Sample Date"
        ),
        selected = "Location"
      ),

      selectInput(
        ns("selected_group"),
        "Diagram",
        choices = NULL
      ),

      radioButtons(
        ns("facet_var"),
        "Facet By",
        choices = c(
          "Location",
          "Sample Date"
        ),
        selected = "Sample Date"
      ),

      hr(),

      checkboxInput(
        ns("animate"),
        "Animate Through Time",
        FALSE
      ),

      conditionalPanel(
        condition = sprintf(
          "input['%s']",
          ns("animate")
        ),

        numericInput(
          ns("fps"),
          "Frames Per Second",
          value = 2,
          min = 1,
          max = 20
        )
      ),

      hr(),

      checkboxInput(
        ns("lines"),
        "Reference Lines",
        FALSE
      ),

      numericInput(
        ns("breaks"),
        "Grid Breaks",
        value = 1,
        min = 0.5,
        step = 0.5
      )
    ),

    bslib::card(
      full_screen = TRUE,

      bslib::card_header(
        textOutput(
          ns("plot_title")
        )
      ),

      conditionalPanel(
        condition = sprintf(
          "!input['%s']",
          ns("animate")
        ),

        plotOutput(
          ns("plot"),
          height = "900px"
        )
      ),

      conditionalPanel(
        condition = sprintf(
          "input['%s']",
          ns("animate")
        ),

        imageOutput(
          ns("animation"),
          height = "900px"
        )
      )
    )
  )
}
