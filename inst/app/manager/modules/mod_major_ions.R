majorIonsServer <- function(
  id,
  data
) {
  moduleServer(
    id,
    function(
      input,
      output,
      session
    ) {
      major_ion_data <- reactive({
        req(data())

        results <- major_ions(
          data()
        )

        if (
          isTRUE(
            input$show_complete_only
          )
        ) {
          results <- results |>

            dplyr::filter(
              dplyr::if_all(
                dplyr::everything(),
                ~ !is.na(.x)
              )
            )
        }

        results
      })

      output$table <- DT::renderDT({
        DT::datatable(
          major_ion_data(),

          rownames = FALSE,

          extensions = "Buttons",

          options = list(
            pageLength = 25,

            scrollX = TRUE,

            dom = "Bfrtip",

            buttons = c(
              "copy",
              "csv",
              "excel",
              "print"
            )
          )
        )
      })
    }
  )
}
