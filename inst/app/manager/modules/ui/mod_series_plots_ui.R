timeSeriesUI <- function(id) {
  ns <- NS(id)

  bslib::page_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 350,

      bslib::accordion(
        bslib::accordion_panel(
          "Filters",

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
          )
        ),

        bslib::accordion_panel(
          "Plot Options",

          selectInput(
            ns("layout"),
            "Layout",
            choices = c(
              "Analyte" = "analyte",
              "Location" = "location",
              "Combined" = "combined"
            ),
            selected = "analyte"
          ),

          selectInput(
            ns("scale"),
            "Facet Scale",
            choices = c(
              "fixed",
              "free",
              "free_x",
              "free_y"
            ),
            selected = "free"
          ),

          selectInput(
            ns("scale_y_trans"),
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

          checkboxInput(
            ns("use_background"),
            "Show Background Period",
            FALSE
          ),

          conditionalPanel(
            condition = sprintf(
              "input['%s']",
              ns("use_background")
            ),

            dateRangeInput(
              ns("background"),
              "Background Period",
              start = NULL,
              end = NULL
            )
          ),

          checkboxInput(
            ns("standards"),
            "Show Standards",
            FALSE
          ),

          checkboxInput(
            ns("short_name"),
            "Abbreviate Analyte Name",
            FALSE
          ),

          numericInput(
            ns("pnt"),
            "Point Size",
            value = 2,
            min = 0.5,
            step = 0.5
          ),

          numericInput(
            ns("ncol"),
            "Facet Columns",
            value = 3,
            min = 1
          )
        ),

        bslib::accordion_panel(
          "Trend Options",

          selectInput(
            ns("trend"),
            "Trend",
            choices = c(
              "none",
              "lm",
              "loess",
              "gam",
              "mann_kendall"
            ),
            selected = "none"
          ),

          selectInput(
            ns("trend_label"),
            "Trend Label",
            choices = c(
              "None" = "none",
              "Compact" = "compact",
              "Full" = "full"
            ),
            selected = "compact"
          ),

          checkboxInput(
            ns("trend_label_sig_only"),
            "Label Only Significant Trends",
            TRUE
          ),

          checkboxInput(
            ns("trend_ci"),
            "Trend Confidence Interval",
            FALSE
          ),

          numericInput(
            ns("trend_conf_level"),
            "Trend Confidence Level",
            value = 0.95,
            min = 0,
            max = 1,
            step = 0.01
          )
        ),

        open = c("Filters")
      )
    ),

    uiOutput(
      ns("plot_ui")
    )
  )
}
