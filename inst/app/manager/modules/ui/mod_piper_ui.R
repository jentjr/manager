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
        choices = c(
          "strict",
          "exact",
          "normalized"
        )
      ),

      selectizeInput(
        ns("scale_analyte"),
        "Scale Analyte",
        choices = NULL,
        multiple = FALSE
      ),

      selectInput(
        ns("group_col"),
        "Shape Grouping",
        choices = c("None" = "")
      ),

      textInput(
        ns("title"),
        "Plot Title"
      ),

      sliderInput(
        ns("transparency"),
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
        value = 3
      ),

      sliderInput(
        ns("label_size"),
        "Label Size",
        min = 2,
        max = 8,
        value = 3
      ),

      hr(),

      checkboxInput(
        ns("animate"),
        "Animate Through Time",
        FALSE
      ),

      conditionalPanel(
        sprintf(
          "input['%s']",
          ns("animate")
        ),

        sliderInput(
          ns("fps"),
          "Frames Per Second",
          min = 1,
          max = 10,
          value = 2
        )
      ),

      hr(),

      bslib::accordion(
        bslib::accordion_panel(
          "Major Ion Definitions",

          selectizeInput(
            ns("x_cation"),
            "Calcium",
            choices = NULL
          ),

          selectizeInput(
            ns("y_cation"),
            "Magnesium",
            choices = NULL
          ),

          selectizeInput(
            ns("z_cation"),
            "Sodium + Potassium",
            choices = NULL,
            multiple = TRUE
          ),

          selectizeInput(
            ns("x_anion"),
            "Chloride + Fluoride",
            choices = NULL,
            multiple = TRUE
          ),

          selectizeInput(
            ns("y_anion"),
            "Alkalinity",
            choices = NULL
          ),

          selectizeInput(
            ns("z_anion"),
            "Sulfate",
            choices = NULL
          )
        ),

        bslib::accordion_panel(
          "Labels",

          textInput(
            ns("x_cation_label"),
            "Calcium Label",
            "Ca"
          ),

          textInput(
            ns("y_cation_label"),
            "Magnesium Label",
            "Mg"
          ),

          textInput(
            ns("z_cation_label"),
            "Sodium/Potassium Label",
            "Na + K"
          ),

          textInput(
            ns("x_anion_label"),
            "Chloride/Fluoride Label",
            "Cl + F"
          ),

          textInput(
            ns("y_anion_label"),
            "Alkalinity Label",
            "HCO[3] + CO[3]"
          ),

          textInput(
            ns("z_anion_label"),
            "Sulfate Label",
            "SO4"
          ),

          textInput(
            ns("x_z_anion_label"),
            "Upper Left Diamond",
            "SO4 + Cl + F"
          ),

          textInput(
            ns("x_y_cation_label"),
            "Upper Right Diamond",
            "Ca + Mg"
          )
        )
      )
    ),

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
