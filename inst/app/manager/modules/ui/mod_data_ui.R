dataUI <- function(id) {
  ns <- NS(id)

  fluidPage(
    fluidRow(
      column(
        12,
        align = "right",

        downloadButton(
          ns("data_download"),
          "Download Data"
        )
      )
    ),

    br(),

    tabsetPanel(
      tabPanel(
        "Long Format",
        DTOutput(
          ns("data_table")
        )
      ),

      tabPanel(
        "Wide Format",
        DTOutput(
          ns("wide_table")
        )
      )
    )
  )
}
