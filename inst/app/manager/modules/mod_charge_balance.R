chargeBalanceServer <- function(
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
      #---------------------------------------
      # Compute charge balance
      #---------------------------------------

      charge_balance_data <- reactive({
        req(data())

        results <- charge_balance(
          data()
        )

        error_col <- names(
          results
        ) |>
          stringr::str_subset(
            stringr::regex(
              "error|balance",
              ignore_case = TRUE
            )
          ) |>
          dplyr::first()

        req(error_col)

        results |>

          dplyr::mutate(
            abs_error = abs(
              .data[[error_col]]
            ),

            status = dplyr::case_when(
              abs_error <= 5 ~
                "Excellent",

              abs_error <= input$threshold ~
                "Acceptable",

              TRUE ~
                "Review"
            ),

            review_flag = status == "Review",

            review_threshold = input$threshold
          ) |>

          dplyr::arrange(
            dplyr::desc(
              abs_error
            )
          )
      })

      #---------------------------------------
      # Filtered table
      #---------------------------------------

      filtered_results <- reactive({
        results <- charge_balance_data()

        if (
          isTRUE(
            input$show_failures_only
          )
        ) {
          results <- results |>

            dplyr::filter(
              status == "Review"
            )
        }

        results
      })

      #---------------------------------------
      # KPI Cards
      #---------------------------------------

      output$excellent_n <- renderText({
        charge_balance_data() |>

          dplyr::filter(
            status == "Excellent"
          ) |>

          nrow()
      })

      output$acceptable_n <- renderText({
        charge_balance_data() |>

          dplyr::filter(
            status == "Acceptable"
          ) |>

          nrow()
      })

      output$review_n <- renderText({
        charge_balance_data() |>

          dplyr::filter(
            status == "Review"
          ) |>

          nrow()
      })

      #---------------------------------------
      # Export Review Samples
      #---------------------------------------

      output$download_review <- downloadHandler(
        filename = function() {
          paste0(
            "charge_balance_review_",
            Sys.Date(),
            ".csv"
          )
        },

        content = function(file) {
          charge_balance_data() |>

            dplyr::filter(
              status == "Review"
            ) |>

            readr::write_csv(
              file
            )
        }
      )

      #---------------------------------------
      # Data Table
      #---------------------------------------

      output$table <- DT::renderDT({
        DT::datatable(
          filtered_results(),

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
        ) |>

          DT::formatRound(
            "abs_error",
            digits = 2
          ) |>

          DT::formatStyle(
            "status",

            target = "row",

            backgroundColor = DT::styleEqual(
              c(
                "Excellent",
                "Acceptable",
                "Review"
              ),

              c(
                "#d4edda",
                "#fff3cd",
                "#f8d7da"
              )
            )
          ) |>

          DT::formatStyle(
            "status",

            fontWeight = "bold"
          )
      })
    }
  )
}
