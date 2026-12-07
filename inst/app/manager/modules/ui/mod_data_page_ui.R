dataPageUI <- function(id) {
  ns <- NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      selectDataUI(
        ns("select_data")
      ),

      bslib::input_task_button(
        ns("run_query"),
        "Load Data"
      )
    ),

    bslib::card(
      full_screen = TRUE,

      fillable = TRUE,

      bslib::card_header(
        "Selected Data",

        tags$div(
          class = "ms-auto",

          downloadButton(
            ns("data-data_download"),
            label = NULL,
            icon = icon("download")
          )
        )
      ),

      dataUI(
        ns("data")
      )
    )
  )
}
