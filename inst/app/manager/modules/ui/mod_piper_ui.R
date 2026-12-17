piperUI <- function(id) {
  ns <- NS(id)

  bslib::page_sidebar(
    sidebar = bslib::sidebar(
      # -----------------------------------------
      # Data selection
      # -----------------------------------------

      selectizeInput(
        ns("locations"),
        "Locations",
        choices = NULL,
        multiple = TRUE
      ),

      selectizeInput(
        ns("scale_analyte"),
        "Scale Point Size by Analyte",
        choices = NULL
      ),

      selectInput(
        ns("color_col"),
        "Point Color",
        choices = c(
          "Location (Default)" = ""
        )
      ),

      selectInput(
        ns("shape_col"),
        "Point Shape",
        choices = c(
          "None" = ""
        )
      ),

      textInput(
        ns("title"),
        "Plot Title"
      ),

      hr(),

      # -----------------------------------------
      # Point aesthetics
      # -----------------------------------------

      sliderInput(
        ns("alpha"),
        "Transparency",
        min = 0,
        max = 1,
        value = 0.7,
        step = 0.05
      ),

      sliderInput(
        ns("point_size"),
        "Point Size",
        min = 1,
        max = 10,
        value = 3,
        step = 0.5
      ),

      sliderInput(
        ns("max_point_size"),
        "Maximum Point Size",
        min = 3,
        max = 20,
        value = 8,
        step = 0.5
      ),

      sliderInput(
        ns("label_size"),
        "Chemical Label Size",
        min = 1,
        max = 8,
        value = 3,
        step = 0.5
      ),

      hr(),

      # -----------------------------------------
      # Animation
      # -----------------------------------------

      checkboxInput(
        ns("animate"),
        "Animate Through Time",
        value = FALSE
      ),

      conditionalPanel(
        condition = sprintf(
          "input['%s']",
          ns("animate")
        ),

        sliderInput(
          ns("fps"),
          "Frames Per Second",
          min = 1,
          max = 10,
          value = 2,
          step = 1
        )
      ),

      hr(),

      # -----------------------------------------
      # Advanced settings
      # -----------------------------------------

      bslib::accordion(
        bslib::accordion_panel(
          "Major Ion Definitions",

          selectizeInput(
            ns("x_cation"),
            "Calcium",
            choices = NULL,
            selected = "calcium"
          ),

          selectizeInput(
            ns("y_cation"),
            "Magnesium",
            choices = NULL,
            selected = "magnesium"
          ),

          selectizeInput(
            ns("z_cation"),
            "Sodium + Potassium",
            choices = NULL,
            multiple = TRUE,
            selected = c("sodium", "potassium")
          ),

          selectizeInput(
            ns("x_anion"),
            "Chloride",
            choices = NULL,
            selected = "chloride"
          ),

          selectizeInput(
            ns("y_anion"),
            "Bicarbonate",
            choices = NULL,
            selected = "bicarbonate"
          ),

          selectizeInput(
            ns("z_anion"),
            "Sulfate",
            choices = NULL,
            selected = "sulfate"
          )
        ),

        bslib::accordion_panel(
          "Hydrochemical Facies",

          selectInput(
            ns("facies_labels"),
            "Facies Labels",
            choices = c(
              "None" = "none",
              "Unique Water Types" = "unique",
              "All Samples" = "all"
            ),
            selected = "none"
          ),

          sliderInput(
            ns("facies_threshold"),
            "Dominance Threshold (%)",
            min = 35,
            max = 100,
            value = 50,
            step = 5
          ),

          sliderInput(
            ns("facies_label_size"),
            "Facies Label Size",
            min = 1,
            max = 6,
            value = 2.5,
            step = 0.5
          )
        ),

        bslib::accordion_panel(
          "Grid and Percentage Labels",

          sliderInput(
            ns("grid_interval"),
            "Grid Interval (%)",
            min = 10,
            max = 50,
            value = 20,
            step = 10
          ),

          sliderInput(
            ns("percentage_label_size"),
            "Percentage Label Size",
            min = 1,
            max = 6,
            value = 2.5,
            step = 0.5
          )
        ),

        bslib::accordion_panel(
          "Chemical Labels",

          textInput(
            ns("x_cation_label"),
            "Calcium Label",
            'Ca^{"2+"}'
          ),

          textInput(
            ns("y_cation_label"),
            "Magnesium Label",
            'Mg^{"2+"}'
          ),

          textInput(
            ns("z_cation_label"),
            "Sodium/Potassium Label",
            'Na^{"+"} + K^{"+"}'
          ),

          textInput(
            ns("x_anion_label"),
            "Chloride Label",
            'Cl^{"-"}'
          ),

          textInput(
            ns("y_anion_label"),
            "Bicarbonate Label",
            'HCO[3]^{"-"}'
          ),

          textInput(
            ns("z_anion_label"),
            "Sulfate Label",
            'SO[4]^{"2-"}'
          ),

          textInput(
            ns("x_z_anion_label"),
            "Upper Left Diamond",
            'SO[4]^{"2-"} + Cl^{"-"}'
          ),

          textInput(
            ns("x_y_cation_label"),
            "Upper Right Diamond",
            'Ca^{"2+"} + Mg^{"2+"}'
          )
        )
      )
    ),

    # ---------------------------------------------
    # Plot output
    # ---------------------------------------------

    bslib::card(
      full_screen = TRUE,

      conditionalPanel(
        condition = sprintf(
          "!input['%s']",
          ns("animate")
        ),

        shinycssloaders::withSpinner(
          plotOutput(
            ns("plot"),
            height = "90vh"
          ),
          type = 8
        )
      ),

      conditionalPanel(
        condition = sprintf(
          "input['%s']",
          ns("animate")
        ),

        shinycssloaders::withSpinner(
          imageOutput(
            ns("animation"),
            height = "90vh"
          ),
          type = 8
        )
      )
    )
  )
}
