plotsUI <- function(id) {
  ns <- NS(id)

  fluidPage(
    sidebarLayout(
      sidebarPanel(
        #=====================================
        # Time Series
        #=====================================

        conditionalPanel(
          condition = sprintf(
            "input['%s'] == 'Time Series'",
            ns("plot_tab")
          ),

          h4("Time Series Filters"),

          selectizeInput(
            ns("ts_locations"),
            "Wells",
            choices = NULL,
            multiple = TRUE
          ),

          selectizeInput(
            ns("ts_analytes"),
            "Parameters",
            choices = NULL,
            multiple = TRUE
          ),

          tags$hr(),

          h4("Time Series Options"),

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

          checkboxInput(
            ns("trend_ci"),
            "Trend Confidence Interval",
            FALSE
          ),

          numericInput(
            ns("trend_conf_level"),
            "Trend Confidence Level",
            value = 0.95
            min = 0,
            max = 1
        ),

          checkboxInput(
            ns("trend_label_sig_only"),
            "Label Only Significant Trends",
            TRUE
          ),

          checkboxInput(
            ns("short_name"),
            "Abbreviate Analyte Name",
            FALSE
          ),

          numericInput(
            ns("ncol"),
            "Facet Columns",
            value = 3,
            min = 1
          )
        ),

        #=====================================
        # Boxplots
        #=====================================

        conditionalPanel(
          condition = sprintf(
            "input['%s'] == 'Boxplots'",
            ns("plot_tab")
          ),

          h4("Boxplot Filters"),

          selectizeInput(
            ns("box_locations"),
            "Wells",
            choices = NULL,
            multiple = TRUE
          ),

          selectizeInput(
            ns("box_analytes"),
            "Parameters",
            choices = NULL,
            multiple = TRUE
          ),

          tags$hr(),

          h4("Boxplot Options"),

          numericInput(
            ns("box_coef"),
            "Whisker Coefficient",
            value = 1.5,
            min = 0
          ),

          selectInput(
            ns("box_scale"),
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
            ns("box_points"),
            "Show Points",
            FALSE
          ),

          checkboxInput(
            ns("box_notch"),
            "Show Notches",
            FALSE
          ),

          checkboxInput(
            ns("box_ci"),
            "Show Mean CI",
            FALSE
          ),

          checkboxInput(
            ns("box_standards"),
            "Show Standards",
            FALSE
          ),

          checkboxInput(
            ns("box_flip"),
            "Flip Axes",
            FALSE
          ),

          numericInput(
            ns("box_pnt"),
            "Point Size",
            value = 2,
            min = 0.5,
            step = 0.5
          )
        ),

        #=====================================
        # Correlation
        #=====================================

        conditionalPanel(
          condition = sprintf(
            "input['%s'] == 'Correlation'",
            ns("plot_tab")
          ),

          h4("Correlation Filters"),

          selectizeInput(
            ns("corr_locations"),
            "Wells",
            choices = NULL,
            multiple = TRUE
          ),

          selectizeInput(
            ns("corr_analytes"),
            "Parameters",
            choices = NULL,
            multiple = TRUE
          ),

          tags$hr(),

          helpText(
            "Select at least two analytes to generate a correlation matrix."
          )
        )
      ),

      mainPanel(
        tabsetPanel(
          id = ns("plot_tab"),

          tabPanel(
            "Time Series",

            uiOutput(
              ns("ts_plot_ui")
            )
          ),

          tabPanel(
            "Boxplots",

            uiOutput(
              ns("box_plot_ui")
            )
          ),

          tabPanel(
            "Correlation",

            plotOutput(
              ns("corr_plot"),
              height = "900px"
            )
          )
        )
      )
    )
  )
}
