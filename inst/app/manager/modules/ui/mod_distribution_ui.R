distributionUI <- function(id) {
  ns <- NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 300,

      selectizeInput(
        ns("locations"),
        "Locations",
        choices = NULL,
        multiple = TRUE
      ),

      selectizeInput(
        ns("analytes"),
        "Analytes",
        choices = NULL,
        multiple = TRUE
      ),

      checkboxGroupInput(
        ns("group_vars"),
        "Grouping Variables",
        choices = NULL
      ),

      tags$hr(),

      checkboxInput(
        ns("manual_config"),
        "Override automatic distribution guidance",
        value = FALSE
      ),

      conditionalPanel(
        sprintf(
          "input['%s']",
          ns("manual_config")
        ),

        selectInput(
          ns("fit_method"),
          "Distribution Selection Method",

          choices = c(
            "Shapiro-Francia" = "sf",
            "Shapiro-Wilk" = "sw",
            "Probability Plot Correlation" = "ppcc",
            "ProUCL Algorithm" = "proucl"
          ),

          selected = "sf"
        ),

        checkboxGroupInput(
          ns("candidate_distributions"),
          "Candidate Distributions",

          choices = c(
            "Normal" = "norm",
            "Lognormal" = "lnorm",
            "Gamma" = "gamma",
            "Weibull" = "weibull"
          ),

          selected = c(
            "norm",
            "lnorm"
          )
        ),

        numericInput(
          ns("alpha"),
          "Goodness-of-Fit Alpha",
          value = 0.05,
          min = 0.001,
          max = 0.25,
          step = 0.01
        )
      ),

      conditionalPanel(
        sprintf(
          "!input['%s']",
          ns("manual_config")
        ),

        helpText(
          paste(
            "Distribution methods are selected",
            "automatically using",
            "statistical_decision() and",
            "derive_decision()."
          )
        )
      )
    ),

    tagList(
      bslib::layout_column_wrap(
        width = 1 / 4,

        bslib::value_box(
          title = "Distribution Groups",
          value = textOutput(ns("n_groups"))
        ),

        bslib::value_box(
          title = "Primary Recommendation",
          value = textOutput(ns("primary_method"))
        ),

        bslib::value_box(
          title = "Censored Groups",
          value = textOutput(ns("n_censored"))
        ),

        bslib::value_box(
          title = "Problematic Groups",
          value = textOutput(ns("n_problematic"))
        ),

        bslib::value_box(
          title = "High Censoring",
          value = textOutput(ns("n_high_censor"))
        ),

        bslib::value_box(
          title = "Extreme Censoring",
          value = textOutput(ns("n_extreme_censor"))
        ),

        bslib::value_box(
          title = "Locations",
          value = textOutput(ns("n_locations"))
        ),

        bslib::value_box(
          title = "Analytes",
          value = textOutput(ns("n_analytes"))
        ),

        bslib::value_box(
          title = "Observations",
          value = textOutput(ns("n_observations"))
        )
      ),

      bslib::layout_columns(
        col_widths = c(6, 6),

        bslib::card(
          full_screen = TRUE,

          bslib::card_header(
            "Analysis Configuration"
          ),

          verbatimTextOutput(
            ns("active_config")
          ),

          tags$hr(),

          h5("Grouping"),

          textOutput(
            ns("active_grouping")
          )
        ),

        bslib::card(
          full_screen = TRUE,

          bslib::card_header(
            "Recommendation Summary"
          ),

          DT::DTOutput(
            ns("recommendation_table")
          )
        )
      ),

      bslib::card(
        full_screen = TRUE,

        bslib::card_header(
          "Distribution Analysis"
        ),

        DT::DTOutput(
          ns("table")
        )
      )
    )
  )
}
