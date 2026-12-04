dataServer <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    output$data_table <- DT::renderDT({
      req(data())
      data()
    })

    output$wide_table <- DT::renderDT({
      req(data())
      to_wide(data())
    })

    output$data_download <- downloadHandler(
      filename = function() {
        paste0(
          "manager_export_",
          Sys.Date(),
          ".xlsx"
        )
      },
      content = function(file) {
        write_excel(data(), file)
      }
    )
  })
}
