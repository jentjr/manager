dataServer <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    output$data_table <- DT::renderDT({
      req(data())

      DT::datatable(
        data(),
        options = list(
          scrollX = TRUE,
          pageLength = 25,
          autoWidth = TRUE
        )
      )
    })

    output$wide_table <- DT::renderDT({
      req(data())

      DT::datatable(
        to_wide(data()),
        options = list(
          scrollX = TRUE,
          pageLength = 25,
          autoWidth = TRUE
        )
      )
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
