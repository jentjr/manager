dataPageUI <- function(id) {
  ns <- NS(id)

  bslib::page_sidebar(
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

      bslib::card_header(
        "Selected Data"
      ),

      dataUI(
        ns("data")
      )
    )
  )
}
